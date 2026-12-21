(*****************************************************************************

  Liquidsoap, a programmable stream generator.
  Copyright 2003-2026 Savonet team

  This program is free software; you can redistribute it and/or modify
  it under the terms of the GNU General Public License as published by
  the Free Software Foundation; either version 2 of the License, or
  (at your option) any later version.

  This program is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
  GNU General Public License for more details, fully stated in the COPYING
  file at the root of the liquidsoap distribution.

  You should have received a copy of the GNU General Public License
  along with this program; if not, write to the Free Software
  Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301  USA

 *****************************************************************************)

open Mm

exception Unavailable

module Queue = Queues.Queue
module WeakQueue = Queues.WeakQueue
module Per_cycle = Per_cycle

type readiness = { cached : int; can_generate : bool }
type seek_outcome = (int, exn * Printexc.raw_backtrace) result
type seek_request = { length : int; answer : seek_outcome -> unit }

let seek_result = function
  | Ok seeked -> seeked
  | Error (exn, bt) -> Printexc.raise_with_backtrace exn bt

(* Why a source's data stops where it does in a cycle. [`Pause]: the track
   goes on, and the source must be asked again before it produces more. *)
type segment_end = [ `Full | `Track_end | `Pause | `Late ]

let asks_again = function `Track_end | `Pause -> true | `Full | `Late -> false

(* How the first sample that follows a track end is delivered: beginning a
   track, continuing the current one, or as the source gives it. *)
type entry = [ `Track | `Continue | `As_is ]
type active = < id : string ; reset : unit ; output : unit >
type source_type = [ `Passive | `Active of active | `Output of active ]
type self_sync = Source_sync.t

(** {1 Sources} *)

(** Instrumentation. *)

type metadata = (int * Frame.metadata) list

type watcher = {
  wake_up :
    fallible:bool ->
    source_type:source_type ->
    id:string ->
    ctype:Frame.content_type ->
    clock_id:string ->
    unit;
  sleep : unit -> unit;
  generate_frame :
    start_time:float ->
    end_time:float ->
    length:int ->
    has_track_mark:bool ->
    metadata:metadata ->
    unit;
  before_streaming_cycle : unit -> unit;
  after_streaming_cycle : unit -> unit;
}

type position_callback = {
  mode : [ `Remaining | `Elapsed ];
  allow_partial : bool;
  position : unit -> int;
  on_position : pos:float -> Frame.metadata -> unit;
  mutable executed : bool;
}

type after_frame_payload = { frame : Frame.t; cache : Frame.t option }

type on_metadata =
  [ `Metadata of Frame.metadata -> unit | `Track of Frame.metadata -> unit ]

type on_frame =
  [ on_metadata
  | `Position of position_callback
  | `Before_frame of Frame.t option -> unit
  | `After_frame of after_frame_payload -> unit ]

let source_log = Log.make ["source"]
let conf = Dtools.Conf.void ~p:(Configure.conf#plug "source") "Source settings"

let conf_strict =
  Dtools.Conf.bool ~p:(conf#plug "strict") ~d:false
    "Stop the process when a source breaks its contract, instead of logging \
     it. Meant for tests."

let check_sleep ~activations ~s =
 fun src ->
  if List.memq src (WeakQueue.elements activations) then (
    (s#log : Log.t)#critical
      "Unbalanced activations! %s was cleaned-up without calling #sleep on %s! \
       Please report to the developers."
      src#id s#id;
    s#sleep src)

let max_script_callbacks = 5

let on_finalize ~on_collect id =
 fun () ->
  Callbacks.run ~prepare:ignore on_collect (fun fn () -> fn ());
  source_log#info "Source %s is collected." !id

class virtual operator ?(stack = []) ?clock ~name sources =
  let frame_type = Type.var () in
  let clock = match clock with Some c -> c | None -> Clock.create ~stack () in
  let id = ref (Utils.generate_id ~category:"source" name) in
  let on_collect = Callbacks.create () in
  object (self)
    (** Monitoring *)
    val mutable watchers = []

    (** Sources and their activations. *)
    val mutable sources : (Clock.activation option * operator) list =
      List.map (fun s -> (None, s)) sources

    method release_source s =
      let rec filter_source = function
        | (a, s') :: ret when s == s' ->
            Option.iter s'#sleep a;
            ret
        | v :: ret -> v :: filter_source ret
        | [] -> []
      in
      sources <- filter_source sources

    method add_watcher w =
      if watchers = [] then (
        self#on_before_streaming_cycle (fun () ->
            self#iter_watchers (fun w -> w.before_streaming_cycle ()));
        self#on_after_streaming_cycle (fun () ->
            self#iter_watchers (fun w -> w.after_streaming_cycle ())));
      watchers <- w :: watchers

    method private iter_watchers fn = List.iter fn watchers
    method clock = clock

    initializer
      List.iter
        (fun (_, s) -> Clock.unify ~pos:self#pos self#clock s#clock)
        sources;
      Clock.attach self#clock (self :> Clock.source)

    val stack = Unifier.make stack
    method stack = Unifier.deref stack

    method set_stack p =
      Unifier.set stack p;
      Clock.set_stack clock p

    method stack_unifier = stack
    method pos = match Unifier.deref stack with [] -> None | p :: _ -> Some p

    (** Logging and identification *)

    val mutable log = source_log
    method private create_log = log <- Log.make [self#id]
    method log = log
    method id = !id

    method set_id ?(force = true) s =
      let s =
        Re.Pcre.substitute
          ~rex:(Re.Pcre.regexp "[ \t\n.]")
          ~subst:(fun _ -> "_")
          s
      in
      if force && s <> self#id then (
        id := Utils.generate_id ~category:"source" s;

        (* Sometimes the ID is changed during initialization, in order to make it
         equal to the server name, which is only registered at initialization
         time in order to avoid bloating from unused sources. If the ID
         changes, and [log] has already been initialized, reset it. *)
        if log != source_log then self#create_log)

    val lock_state = Mutex_utils.mk_state ()

    method private mutable_lock : 'a 'b. ('a -> 'b) -> 'a -> 'b =
      Mutex_utils.mutable_lock ~state:lock_state

    method private atomic_lock : 'a 'b. ('a -> 'b) -> 'a -> 'b =
      Mutex_utils.atomic_lock ~state:lock_state

    method virtual fallible : bool
    method source_type : source_type = `Passive
    val mutable _composition : [ `File | `Live | `Passthrough ] = `Passthrough
    method composition = _composition
    method set_composition c = _composition <- c

    (* A source is either tagged explicitly, or it composes like whatever it
       streams: the source it delegates to, or its children when it mixes
       several of them. Only a leaf with neither has nothing to inherit from,
       and a leaf that produces on its own is live. *)
    method resolved_composition : [ `File | `Live ] =
      match self#composition with
        | (`File | `Live) as tag -> tag
        | `Passthrough ->
            let eff = self#effective_source in
            if Oo.id eff <> Oo.id self then eff#resolved_composition
            else (
              match sources with
                | [] -> `Live
                | children ->
                    if
                      List.for_all
                        (fun (_, s) -> s#resolved_composition = `File)
                        children
                    then `File
                    else `Live)

    (* Under [commands_m], so that a command registered while the source goes
       to sleep is either removed by that sleep or not added at all. *)
    val commands_m = Mutex.create ()
    val mutable registered_commands = []

    method register_command ?usage ~descr name cmd =
      let register () =
        Mutex.protect commands_m (fun () ->
            if
              self#is_up
              && not
                   (List.exists
                      (fun (_, registered) -> registered = name)
                      registered_commands)
            then (
              let ns = [self#id] in
              Server.add ~ns ?usage ~descr name cmd;
              registered_commands <- (ns, name) :: registered_commands))
      in
      self#on_wake_up register;
      register ()

    initializer
      self#on_sleep (fun () ->
          Mutex.protect commands_m (fun () ->
              List.iter
                (fun (ns, name) -> Server.remove ~ns name)
                registered_commands;
              registered_commands <- []))

    method active =
      match self#source_type with
        | `Passive -> false
        | `Output _ | `Active _ -> true

    method virtual private self_sync : self_sync
    val mutable self_sync_source = None

    method private self_sync_source =
      match self_sync_source with
        | None ->
            let s =
              Clock.Sync_source.generic
                ~name:(Printf.sprintf "source(id=%s)" self#id)
            in
            self_sync_source <- Some s;
            s
        | Some s -> s

    method source_sync self_sync =
      if self_sync then Some self#self_sync_source else None

    val mutable settled_self_sync : self_sync option = None

    (* Set when a source changed what it reads after the answers of a cycle
       were settled. The answer is then computed again the next time it is
       asked for, from the answers below it, which are refreshed the same way:
       a source created during the cycle closes it after its reader, so
       refreshing in closing order would read it too early. *)
    val mutable settled_stale = false

    method private current_settled =
      if settled_stale && self#is_up then (
        settled_stale <- false;
        settled_self_sync <- Some self#self_sync);
      settled_self_sync

    method source_state = Option.bind self#current_settled snd
    val mutable own_sync_source : Clock.Sync_source.t option = None

    method private set_sync_source sync_source =
      own_sync_source <- sync_source;
      if self#is_up then settled_self_sync <- Some self#self_sync

    method private dynamic_self_sync : self_sync = (`Dynamic, own_sync_source)
    val cycle_open = Atomic.make false

    (* The answer at the start of the last cycle, if any: what a caller outside
       the streaming thread gets. *)
    val last_ready : bool option Atomic.t = Atomic.make None

    (* The tick in which a probe was last requested: one is enough. *)
    val probe_requested = Atomic.make (-1)
    val cycle_readiness : readiness Per_cycle.t = Per_cycle.make ()
    val cycle_produced : unit Per_cycle.t = Per_cycle.make ()
    val cycle_self_sync : self_sync Per_cycle.t = Per_cycle.make ()

    (* Outside a cycle, or the streaming thread, this is the last answer
       settled: computing one would ask the children whether they are ready and
       open their cycle early. *)
    method cached_self_sync =
      match Per_cycle.find cycle_self_sync with
        | Some settled when Atomic.get cycle_open -> settled
        | _ when Atomic.get cycle_open && Clock.animating self#clock ->
            self#per_cycle cycle_self_sync (fun () -> self#self_sync)
        | _ -> (
            match self#current_settled with
              | Some settled -> settled
              | None -> self#self_sync)

    method sync_source =
      if Atomic.get cycle_open then snd self#cached_self_sync
      else self#source_state

    method blocking_io = false

    (* Type describing the contents of the frame: this should be a record
       whose fields (audio, video, etc.) indicate the kind of contents we
       have (e.g. {audio : pcm}). *)
    method frame_type = frame_type

    (* Content type should not be computed before
       the source has been asked to wake up. *)
    val mutable content_type_computation_allowed = false

    method content_type_computation_allowed =
      content_type_computation_allowed <- true

    val mutable ctype = None
    method has_content_type = ctype <> None

    (* Content type. *)
    method content_type =
      match ctype with
        | Some ctype -> ctype
        | None ->
            if not content_type_computation_allowed then
              failwith
                (Printf.sprintf
                   "Early computation of source content-type detected for \
                    source %s on clock %s!"
                   self#id (Clock.name self#clock));
            self#log#debug "Assigning source content type for frame type: %s"
              (Type.to_string self#frame_type);
            let ct = Frame_type.content_type self#frame_type in
            self#log#debug "Content type: %s" (Frame.string_of_content_type ct);
            ctype <- Some ct;
            ct

    val mutable audio_channels = -1

    method private audio_channels =
      match audio_channels with
        | -1 ->
            let c =
              match
                Frame.Fields.find_opt Frame.Fields.audio self#content_type
              with
                | Some c when Content.Audio.is_format c ->
                    Content.Audio.channels_of_format c
                | Some c when Content_pcm_s16.is_format c ->
                    Content_pcm_s16.channels_of_format c
                | Some c when Content_pcm_f32.is_format c ->
                    Content_pcm_f32.channels_of_format c
                | _ -> raise Content.Invalid
            in
            audio_channels <- c;
            c
        | c -> c

    val mutable samplerate = -1.

    method private samplerate =
      match samplerate with
        | -1. ->
            let s = float_of_int (Lazy.Mutexed.force Frame.audio_rate) in
            samplerate <- s;
            s
        | s -> s

    val mutable video_dimensions = None

    method private video_dimensions =
      match video_dimensions with
        | None ->
            let dim =
              Content.Video.dimensions_of_format
                (Option.get
                   (Frame.Fields.find_opt Frame.Fields.video self#content_type))
            in
            video_dimensions <- Some dim;
            dim
        | Some dim -> dim

    val on_wake_up : (unit -> unit) Callbacks.t = Callbacks.create ()
    method register_on_wake_up fn = Callbacks.register on_wake_up fn
    method on_wake_up fn = Callbacks.add on_wake_up fn
    val mutable on_activation = []
    method on_activation fn = on_activation <- on_activation @ [fn]

    initializer
      self#on_wake_up (fun () ->
          (* Children woken before a failing one keep their activation in
             [sources], for [wake_up] to put them back to sleep. *)
          let failure = ref None in
          sources <-
            List.map
              (fun (a, s) ->
                assert (a = None);
                if !failure <> None then (None, s)
                else (
                  try (Some (s#wake_up (self :> Clock.source)), s)
                  with exn ->
                    failure := Some (exn, Printexc.get_raw_backtrace ());
                    (None, s)))
              sources;
          Option.iter
            (fun (exn, bt) -> Printexc.raise_with_backtrace exn bt)
            !failure;
          self#iter_watchers (fun w ->
              w.wake_up ~fallible:self#fallible ~source_type:self#source_type
                ~id:self#id ~ctype:self#content_type
                ~clock_id:(Clock.name self#clock)))

    method private sleep_sources =
      sources <-
        List.map
          (fun (a, s) ->
            Option.iter
              (fun a ->
                try s#sleep a
                with exn ->
                  self#log#severe "Error while putting %s to sleep: %s" s#id
                    (Printexc.to_string exn))
              a;
            (None, s))
          sources

    val is_up = Atomic.make false
    method is_up = Atomic.get is_up
    val activations : Clock.activation WeakQueue.t = WeakQueue.create ()

    (* Only the initializer attaches a source: one woken again after a sleep
       takes back the place that sleep gave up. *)
    val detached_by_sleep = Atomic.make false
    method activations = WeakQueue.elements activations

    method wake_up (src : Clock.source) =
      let activation =
        object
          method id = src#id
        end
      in
      Gc.finalise (check_sleep ~activations ~s:self) activation;
      WeakQueue.push activations activation;
      if Atomic.compare_and_set is_up false true then (
        if Atomic.exchange detached_by_sleep false then
          Clock.attach self#clock (self :> Clock.source);
        try
          self#content_type_computation_allowed;
          if log == source_log then self#create_log;
          source_log#info
            "Source %s gets up from %s with content type: %s and frame type: \
             %s."
            self#id src#id
            (Frame.string_of_content_type self#content_type)
            (Type.to_string self#frame_type);
          self#log#debug "Clock is %s." (Clock.name self#clock);
          self#log#important "Content type is %s."
            (Frame.string_of_content_type self#content_type);
          self#run_callbacks ~prepare:ignore on_wake_up (fun fn () -> fn ())
        with exn ->
          let bt = Printexc.get_raw_backtrace () in
          (* The caller never receives [activation], and going back to sleep
             releases what the callbacks that ran acquired for the next
             [wake_up] to retry. *)
          WeakQueue.filter_out activations (fun a -> a == activation);
          self#actual_sleep;
          Utils.log_exception ~log
            ~bt:(Printexc.raw_backtrace_to_string bt)
            (Printf.sprintf "Error while starting source %s: %s!" self#id
               (Printexc.to_string exn));
          Printexc.raise_with_backtrace exn bt);
      List.iter (fun fn -> fn ()) on_activation;
      activation

    val on_sleep : (unit -> unit) Callbacks.t = Callbacks.create ()
    method register_on_sleep fn = Callbacks.register on_sleep fn
    method on_sleep fn = Callbacks.add on_sleep fn

    method private actual_sleep =
      if Atomic.compare_and_set is_up true false then (
        source_log#info "Source %s gets down." self#id;
        (match self#source_type with
          | `Passive | `Active _ ->
              Clock.detach self#clock (self :> Clock.source);
              Atomic.set detached_by_sleep true
          | `Output _ -> ());
        (* Sources are typically put to sleep while already failing: a shutdown
           error escaping here would kill the clock thread, defeating the
           clock's [on_error] containment. *)
        self#run_callbacks ~prepare:ignore on_sleep (fun fn () ->
            try fn ()
            with exn ->
              let bt = Printexc.get_raw_backtrace () in
              Utils.log_exception ~log
                ~bt:(Printexc.raw_backtrace_to_string bt)
                (Printf.sprintf "Error while shutting down source %s: %s!"
                   self#id (Printexc.to_string exn))))

    method sleep (src : Clock.activation) =
      if not (WeakQueue.exists activations (fun a -> a == src)) then (
        let bt = Printexc.get_callstack 10 in
        Runtime_error.raise
          ~pos:(match self#pos with Some p -> [p] | None -> [])
          ~bt
          ~message:
            (Printf.sprintf
               "Invalid call to sleep on %s: no such activation %s!" self#id
               src#id)
          "source");
      WeakQueue.filter_out activations (fun a -> a == src);
      let frame_pending =
        Atomic.get cycle_open && Per_cycle.find cycle_produced = None
      in
      match (WeakQueue.length activations, Clock.started self#clock) with
        | 0, true when frame_pending ->
            Clock.after_tick self#clock (fun () -> self#actual_sleep)
        | 0, _ -> self#actual_sleep
        | _ -> ()

    method register_on_collect fn = Callbacks.register on_collect fn
    method on_collect fn = Callbacks.add on_collect fn
    val script_callbacks : (string, int) Hashtbl.t = Hashtbl.create 0
    val script_callbacks_m = Mutex.create ()

    method script_callback_counts =
      Mutex.protect script_callbacks_m (fun () ->
          Hashtbl.fold
            (fun name count l -> (name, count) :: l)
            script_callbacks [])

    (* Callbacks a script registers live as long as this source does, so a
       function registering on a source it is handed piles them up every time it
       runs. Counting per name is what lets the warning name the one at fault;
       the engine's own wiring does not come through here, and a handful of it
       is normal anyway. *)
    method register_script_callback name release =
      let count =
        Mutex.protect script_callbacks_m (fun () ->
            let count =
              1
              + Option.value ~default:0 (Hashtbl.find_opt script_callbacks name)
            in
            Hashtbl.replace script_callbacks name count;
            count)
      in
      if count = max_script_callbacks + 1 then
        self#log#important
          "%d %s callbacks registered on %s. If you are registering from a \
           function that runs more than once, keep the value it returns and \
           call its release() method."
          count name self#id;
      let released = Atomic.make false in
      fun () ->
        if Atomic.compare_and_set released false true then (
          Mutex.protect script_callbacks_m (fun () ->
              match Hashtbl.find_opt script_callbacks name with
                | Some count when count <= 1 ->
                    Hashtbl.remove script_callbacks name
                | Some count -> Hashtbl.replace script_callbacks name (count - 1)
                | None -> ());
          release ())

    initializer
      Gc.finalise_last (on_finalize ~on_collect id) self;
      self#on_sleep (fun () ->
          self#sleep_sources;
          self#iter_watchers (fun w -> w.sleep ()))

    initializer
      self#on_wake_up (fun () -> settled_self_sync <- Some self#self_sync);
      self#on_sleep (fun () ->
          settled_self_sync <- None;
          Atomic.set last_ready None)

    (** Streaming *)

    (* Number of maste ticks left in the current track: -1 means unknown, time unit
       is master tick. *)
    method virtual private compute_remaining : int

    (* Moves on when a cycle opens and when the source produces: a value
       settled by another thread from before either is never read back. *)
    val remaining_epoch = Atomic.make 0
    val settled_remaining : (int * int) option Atomic.t = Atomic.make None

    method remaining =
      if not (Atomic.get cycle_open) then self#compute_remaining
      else (
        let epoch = Atomic.get remaining_epoch in
        match Atomic.get settled_remaining with
          | Some (settled_epoch, remaining) when settled_epoch = epoch ->
              remaining
          | _ ->
              let remaining = self#compute_remaining in
              Atomic.set settled_remaining (Some (epoch, remaining));
              remaining)

    val mutable elapsed = 0
    method elapsed = elapsed

    method duration =
      let r = self#remaining in
      let e = self#elapsed in
      if r < 0 || e < 0 then -1 else e + r

    method virtual effective_source : source
    val seek_requests : seek_request Queue.t = Queue.create ()
    val seek_done = Scheduler.Condition.create ()

    (* What the source delivers in the running cycle is settled once it has
       produced: a seek from then on changes the next cycle only. *)
    method private produced_this_cycle =
      Atomic.get cycle_open && Per_cycle.find cycle_produced <> None

    method private carry_out_seeks =
      Queue.flush_iter seek_requests (fun { length; answer } ->
          answer
            (try Ok (self#seek length)
             with exn -> Error (exn, Printexc.get_raw_backtrace ())))

    initializer self#on_sleep (fun () -> self#carry_out_seeks)

    method private queue_seek request =
      Queue.push seek_requests request;
      match Clock.after_segment self#clock (fun () -> self#carry_out_seeks) with
        | () -> ()
        | exception _ -> self#carry_out_seeks

    method private wait_for_seek length =
      let outcome = Atomic.make None in
      self#queue_seek
        {
          length;
          answer =
            (fun answered ->
              Atomic.set outcome (Some answered);
              Scheduler.Condition.signal seek_done);
        };
      Scheduler.Condition.until seek_done (fun () -> Atomic.get outcome <> None);
      seek_result (Option.get (Atomic.get outcome))

    method private cannot_wait_for_seek =
      self#log#important
        "Cannot seek %s from its streaming cycle before it has produced: \
         nothing seeked. Use cue points, e.g. liq_cue_in, to start a track at \
         a given position."
        self#id;
      0

    method request_seek length =
      if
        (not (Clock.started self#clock))
        || Clock.animating self#clock
           && (self#produced_this_cycle || not (Atomic.get cycle_open))
      then self#seek length
      else if Clock.in_animator () && not (Scheduler.parkable ()) then
        self#cannot_wait_for_seek
      else self#wait_for_seek length

    method seek n =
      let s = self#effective_source in
      if (s :> < seek : int -> int >) == (self :> < seek : int -> int >) then 0
      else s#seek n

    method virtual private can_generate_frame : bool
    method virtual private generate_frame : Frame.t

    method is_ready =
      if not (self#is_up && Clock.started self#clock) then false
      else if Clock.animating self#clock then (
        self#before_streaming_cycle;
        self#ready)
      else (
        self#request_probe;
        match Atomic.get last_ready with
          | Some ready -> ready
          | None -> not self#fallible)

    (* A source nobody reads opens no cycle of its own: the streaming thread
       probes it before the tick is over, for the next caller. The clock at the
       top is the one sure to tick: that of an operator nobody reads does not.

       The probe answers an outside caller: nothing it raises may stop the
       clock. *)
    method private request_probe =
      let clock = Clock.top self#clock in
      let probe () =
        try ignore self#is_ready with
          | Clock.Stop_signal -> raise Clock.Stop_signal
          | exn ->
              let bt = Printexc.get_raw_backtrace () in
              Utils.log_exception ~log:self#log
                ~bt:(Printexc.raw_backtrace_to_string bt)
                (Printf.sprintf "Error while checking if %s is ready: %s"
                   self#id (Printexc.to_string exn))
      in
      let tick = Clock.tick_count clock in
      if Atomic.exchange probe_requested tick <> tick then (
        try Clock.on_tick clock probe with Clock.Not_running _ -> ())

    val mutable _cache = None

    (* What the source produced in the running tick, placed in the frame from
       [tick_start]. It is served to every reader of the tick at its own
       position, and what no reader used is held when the tick is over. *)
    val mutable tick_data : Frame.t option = None
    val mutable tick_start = 0

    (* The furthest position any reader used in the tick. *)
    val mutable tick_used = 0

    (* Why the data of the tick stops where it does. *)
    val mutable tick_end : segment_end = `Late

    (* Where the last request was served from: what its reader reports using
       counts from there. *)
    val mutable served_from = 0

    method private per_cycle : 'a. 'a Per_cycle.t -> (unit -> 'a) -> 'a =
      fun settled compute ->
        Per_cycle.get ~on_release:self#on_cycle_release settled compute

    val held_for_cycle : (unit -> unit) list Atomic.t = Atomic.make []

    method private on_cycle_release release =
      let held = Atomic.get held_for_cycle in
      if not (Atomic.compare_and_set held_for_cycle held (release :: held)) then
        self#on_cycle_release release

    method private run_callbacks :
        'a 'payload.
        ?wants:('a -> bool) ->
        prepare:('a list -> 'payload) ->
        'a Callbacks.t ->
        ('a -> 'payload -> unit) ->
        unit =
      fun ?wants ~prepare callbacks apply ->
        let hold =
          if Atomic.get cycle_open then Some self#on_cycle_release else None
        in
        Callbacks.run ?wants ?hold ~prepare callbacks apply

    method private release_cycle_values =
      List.iter (fun release -> release ()) (Atomic.exchange held_for_cycle [])

    val mutable on_before_streaming_cycle = []

    method on_before_streaming_cycle fn =
      on_before_streaming_cycle <- on_before_streaming_cycle @ [fn]

    val mutable on_after_streaming_cycle = []

    method on_after_streaming_cycle fn =
      on_after_streaming_cycle <- on_after_streaming_cycle @ [fn]

    method private cache =
      match _cache with None -> self#empty_frame | Some c -> c

    (* What was produced and not used belongs to the current track: a source
       drops it when that track is aborted. *)
    method private discard_held =
      _cache <- None;
      match tick_data with
        | Some data ->
            tick_data <-
              Some (Frame.slice data (Int.max 0 (tick_used - tick_start)))
        | None -> ()

    method private cache_pos =
      match _cache with None -> 0 | Some c -> Frame.position c

    method private readiness =
      self#per_cycle cycle_readiness (fun () ->
          (* What of the tick's data no reader used yet. *)
          let in_tick =
            match tick_data with
              | Some data ->
                  Int.max 0 (tick_start + Frame.position data - tick_used)
              | None -> 0
          in
          {
            cached = self#cache_pos + in_tick;
            can_generate = self#can_generate_frame;
          })

    method private ready =
      let { cached; can_generate } = self#readiness in
      cached > 0 || can_generate

    (* The sources read while generating place their data where ours lands in
       the frame, after what we hold. *)
    method private generate_at position =
      let reading = Clock.reading_position self#clock in
      Clock.set_reading_position self#clock position;
      Fun.protect
        ~finally:(fun () -> Clock.set_reading_position self#clock reading)
        (fun () -> self#instrumented_generate_frame)

    (* Produces, once per cycle, what follows the data of the tick: the most
       the source can, up to the end of the frame. Nothing once that data
       reaches the end of the frame. *)
    method private produce ~position =
      let size = Lazy.Mutexed.force Frame.size in
      let start =
        match tick_data with
          | None -> position
          | Some data -> tick_start + Frame.position data
      in
      if start < size && Per_cycle.find cycle_produced = None then
        self#per_cycle cycle_produced (fun () ->
            let room = size - start in
            let can_generate = self#readiness.can_generate in
            let buf =
              if can_generate && self#cache_pos < room then
                Frame.append self#cache
                  (self#generate_at (start + self#cache_pos))
              else self#cache
            in
            let buf =
              if room < Frame.position buf then (
                _cache <- Some (Frame.after buf room);
                Frame.slice buf room)
              else (
                _cache <- None;
                buf)
            in
            tick_end <- (if _cache <> None then `Full else self#frame_end buf);
            match tick_data with
              | Some data -> tick_data <- Some (Frame.append data buf)
              | None ->
                  tick_start <- start;
                  tick_used <- start;
                  tick_data <- Some buf;
                  Clock.after_tick self#clock (fun () -> self#close_tick))

    (* The data of the tick from [position], or from its start for a reader
       before it. *)
    method private serve ~position =
      match tick_data with
        | None ->
            served_from <- position;
            self#empty_frame
        | Some data ->
            let offset =
              Int.min (Frame.position data) (Int.max 0 (position - tick_start))
            in
            served_from <- tick_start + offset;
            Frame.after data offset

    (* What no reader used is held, ahead of what was produced past the end of
       the frame. *)
    (* A relay that only passes on what the source it wraps delivers holds
       nothing of its own: that source holds what no reader used. *)
    method private holds_unused = true

    method private close_tick =
      (match tick_data with
        | Some data
          when self#holds_unused && tick_used - tick_start < Frame.position data
          ->
            _cache <-
              Some
                (Frame.append
                   (Frame.after data (Int.max 0 (tick_used - tick_start)))
                   self#cache)
        | _ -> ());
      tick_data <- None

    (* Set from any thread, and from the callbacks of a cycle that is running.
       The abort is carried out by the streaming thread once the running cycle
       is over, or when the source's next cycle opens if that comes first: so
       nothing changes under a cycle in progress, and any number of requests
       amount to one. *)
    val abort_requested = Atomic.make false

    method private carry_out_abort =
      if Atomic.exchange abort_requested false then self#abort_track

    (* The source itself may be asleep: what it forwards the abort to is
       not. With no clock running there is no cycle to wait for. *)
    method request_abort =
      Atomic.set abort_requested true;
      match Clock.after_segment self#clock (fun () -> self#carry_out_abort) with
        | () -> ()
        | exception _ -> self#carry_out_abort

    (* The cycle counts as open only once its readiness is settled: a hook that
       closes the cycle and opens another one finds it not open yet. *)
    method private before_streaming_cycle =
      if not (Atomic.get cycle_open) then (
        self#carry_out_abort;
        Atomic.incr remaining_epoch;
        self#release_cycle_values;
        List.iter (fun fn -> fn ()) on_before_streaming_cycle;
        Atomic.set last_ready (Some self#ready);
        Atomic.set cycle_open true;
        Clock.after_segment self#clock (fun () -> self#after_streaming_cycle);
        settled_stale <- false;
        settled_self_sync <- Some self#cached_self_sync)

    method private after_streaming_cycle =
      List.iter (fun fn -> fn ()) on_after_streaming_cycle;
      self#release_cycle_values;
      Atomic.set cycle_open false;

      if Clock.sync_changed self#clock then settled_stale <- true

    (* Frame generation executes script callbacks which may read the source's
       frame again. Such a re-entrant call must not restart the generation, so
       it reports the data left over from the previous cycle instead. *)
    val mutable generating = false

    method peek_frame =
      let position = Clock.reading_position self#clock in
      let covered =
        match tick_data with
          | Some data -> position < tick_start + Frame.position data
          | None -> false
      in
      if covered then self#serve ~position
      else if not (Atomic.get cycle_open && self#ready) then (
        log#critical "source called while not ready!";
        raise Unavailable)
      else if generating then self#cache
      else (
        generating <- true;
        let fresh = Per_cycle.find cycle_produced = None in
        Fun.protect
          ~finally:(fun () -> generating <- false)
          (fun () -> self#produce ~position);
        if not (Queue.is_empty seek_requests) then self#carry_out_seeks;
        let served = self#serve ~position in
        if fresh then self#check_delivered served;
        served)

    (* An empty segment that does not ask to be read again reads as the end of
       the stream, while a ready source promised data. Under a sync source it
       may be a fault of the device, which the contract allows. A clock that
       stops mid-cycle leaves the inputs read after the stop not ready. *)
    method private check_delivered served =
      if
        Frame.position served = 0
        && self#segment_end = `Late && self#sync_source = None
        && Clock.started self#clock
      then (
        self#log#severe
          "Ready source delivered an empty segment ending late: this is a bug!";
        if conf_strict#get then Tutils.shutdown 1)

    method get_partial_frame cb =
      let data = cb self#peek_frame in
      self#consumed (Frame.position data);
      data

    method consumed n = self#consumed_up_to (served_from + n)

    (* Where, in the frame, the data last served starts. *)
    method private served_from = served_from

    (* Where, in the frame, a reader stopped using this source's data. *)
    method consumed_up_to position = tick_used <- Int.max tick_used position

    (* Whether the source never ends a track on its own. A rule that waits for
       a track boundary would never let go of it. *)
    method endless = false

    (* Whether the source will never deliver again. Declared by the source,
       never deduced from its having nothing to deliver now. An operator is
       exhausted once everything it reads is. *)
    method exhausted =
      self#held = 0 && sources <> []
      && List.for_all (fun (_, s) -> s#exhausted) sources

    (* What the source produced and no reader used yet, in this tick and from
       before it. A source holding data is not exhausted. *)
    method private held =
      let in_tick =
        match tick_data with
          | Some data ->
              Int.max 0
                (tick_start + Frame.position data - Int.max tick_start tick_used)
          | None -> 0
      in
      self#cache_pos + in_tick

    (* Why the data produced in this cycle stops where it does. Only the
       source knows: a short frame alone says nothing. *)
    method segment_end : segment_end =
      match tick_data with None -> `Late | Some _ -> tick_end

    (* An operator's frame ends where that of what it relays does, for the
       same reason. A source that ends a track on its own states it with a
       mark at the end of its data. An operator over several sources cannot
       tell whose track is its own: when one of them stopped, it only says
       that it must be asked again. *)
    method private frame_end frame : segment_end =
      let stopped s = asks_again s#segment_end in
      if List.mem (Frame.position frame) (Frame.track_marks frame) then
        `Track_end
      else (
        match sources with
          | [(_, s)] when stopped s -> s#segment_end
          | _ when List.exists (fun (_, s) -> stopped s) sources -> `Pause
          | _ -> if Frame.is_partial frame then `Late else `Full)

    method get_frame = self#get_partial_frame (fun f -> f)

    method get_mutable_content field =
      let content = Frame.get self#get_frame field in
      (* Optimization is disabled for now. *)
      Content.copy content

    method get_mutable_frame field =
      Frame.set self#get_frame field (self#get_mutable_content field)

    method set_frame_data :
        'a.
        Frame.field ->
        (?offset:int -> ?length:int -> 'a -> Content.data) ->
        'a ->
        Frame.t =
      fun field lift data -> Frame.set_data self#get_frame field lift data

    method private split_frame frame =
      let pos = Frame.position frame in
      match Frame.track_marks frame with
        | 0 :: _ -> (self#empty_frame, Some frame)
        | p :: _ when p > pos ->
            self#log#important
              "split_frame: ignoring out-of-bounds track mark at %d (frame \
               position: %d)"
              p pos;
            (frame, None)
        | p :: _ -> (Frame.slice frame p, Some (Frame.after frame p))
        | [] -> (frame, None)

    method frame_has_track_mark = Frame.has_track_marks self#get_frame

    method frame_track_mark =
      match Frame.track_marks self#get_frame with
        | pos :: _ -> Some pos
        | _ -> None

    method frame_metadata = Frame.get_all_metadata self#get_frame

    (* Where, in the current tick, the data produced so far ends, read without
       producing or consuming any: 0 outside a streaming cycle. *)
    method produced_position =
      match tick_data with
        | Some data -> tick_start + Frame.position data
        | None -> 0

    method frame_position = Frame.position self#get_frame
    method frame_audio_position = Frame.audio_of_main self#frame_position

    (* If possible, end the current track.
       Typically, that signal is just re-routed, or makes the next file
       to be played if there's anything like a file. *)
    method virtual abort_track : unit
    val mutable buffer = None

    method buffer =
      match buffer with
        | Some buffer -> buffer
        | None ->
            let buf = Generator.create ~log:self#log self#content_type in
            buffer <- Some buf;
            buf

    val mutable empty_frame = None

    method empty_frame =
      match empty_frame with
        | Some frame -> frame
        | None ->
            let f = Frame.create ~length:0 self#content_type in
            empty_frame <- Some f;
            f

    val insert_metadata = Atomic.make None

    method insert_metadata ?(override = true) ~new_track m =
      Atomic.set insert_metadata (Some (override, new_track, m))

    method end_of_track = Frame.add_track_mark self#empty_frame 0
    val mutable last_metadata = None
    method last_metadata = last_metadata

    val on_before_frame : (Frame.t option -> unit) Callbacks.t =
      Callbacks.create ()

    val on_after_frame : (after_frame_payload -> unit) Callbacks.t =
      Callbacks.create ()

    val on_position : position_callback Callbacks.t = Callbacks.create ()

    (* One list, so that metadata and track callbacks run in the order they
       were registered. *)
    val on_metadata : on_metadata Callbacks.t = Callbacks.create ()

    method register_on_frame : on_frame -> unit -> unit =
      function
      | `Before_frame fn -> Callbacks.register on_before_frame fn
      | `After_frame fn -> Callbacks.register on_after_frame fn
      | `Position p -> Callbacks.register on_position p
      | (`Metadata _ | `Track _) as fn -> Callbacks.register on_metadata fn

    method on_frame fn =
      let _release = self#register_on_frame fn in
      ()

    val mutable reset_last_metadata_on_track = Atomic.make true

    method reset_last_metadata_on_track =
      Atomic.get reset_last_metadata_on_track

    method set_reset_last_metadata_on_track v =
      Atomic.set reset_last_metadata_on_track v

    method clear_last_metadata = last_metadata <- None

    method private set_last_metadata buf =
      match List.rev (Frame.get_all_metadata buf) with
        | v :: _ -> last_metadata <- Some v
        | _ -> ()

    val mutable on_track_called = false

    initializer
      self#on_before_streaming_cycle (fun () -> on_track_called <- false)

    method private execute_on_track buf =
      if not on_track_called then (
        on_track_called <- true;
        if self#reset_last_metadata_on_track then self#clear_last_metadata;
        self#set_last_metadata buf;
        let _, m =
          Option.value ~default:(0, Frame.Metadata.empty) last_metadata
        in
        self#log#debug "calling on_track handlers..";
        self#run_callbacks ~prepare:ignore on_metadata (fun cb () ->
            match cb with `Track fn -> fn m | `Metadata _ -> ()))

    val mutable last_images = Hashtbl.create 0

    method last_image field =
      match Hashtbl.find_opt last_images field with
        | Some i -> i
        | None ->
            let width, height = self#video_dimensions in
            let i = Video.Canvas.Image.create width height in
            Hashtbl.replace last_images field i;
            i

    method private set_last_image ~field img =
      Hashtbl.replace last_images field img

    val mutable video_generators = Hashtbl.create 0

    method private video_generator ~priv field =
      match Hashtbl.find_opt video_generators (priv, field) with
        | Some g -> g
        | None ->
            let params =
              Content.Video.get_params
                (Frame.Fields.find field self#content_type)
            in
            let g = Content.Video.make_generator params in
            Hashtbl.replace video_generators (priv, field) g;
            g

    method private internal_generate_video ?create ~priv ~field length =
      Content.Video.generate ?create (self#video_generator ~priv field) length

    method private generate_video = self#internal_generate_video ~priv:false

    method private nearest_image ~pos ~last_image buf =
      let nearest =
        List.fold_left
          (fun current (p, img) ->
            match current with
              | Some (p', _) when abs (p' - pos) < abs (p - pos) -> current
              | _ -> Some (p, img))
          None buf.Content.Video.data
      in
      match nearest with Some (_, img) -> img | None -> last_image

    method private normalize_video ~field content =
      let buf = Content.Video.get_data content in
      let data = buf.Content.Video.data in
      let last_image =
        match List.rev data with
          | (_, img) :: _ ->
              self#set_last_image ~field img;
              img
          | [] -> self#last_image field
      in
      Content.Video.lift_data
        (self#internal_generate_video ~field ~priv:true
           ~create:(fun ~pos ~width:_ ~height:_ () ->
             self#nearest_image ~pos ~last_image buf)
           (Content.length content))

    method private normalize_video_content =
      Frame.Fields.mapi (fun field content ->
          if
            Content.Video.is_data content
            && Frame.Fields.mem field self#content_type
          then self#normalize_video ~field content
          else content)

    method private on_position ~end_of_track buf =
      let length = Frame.position buf in
      elapsed <- elapsed + length;
      self#set_last_metadata buf;
      let metadata () =
        snd (Option.value ~default:(0, Frame.Metadata.empty) last_metadata)
      in
      let execute p ~pos m =
        p.executed <- true;
        p.on_position ~pos m
      in
      let reached_end p = p.allow_partial && end_of_track in
      let remaining accepted =
        if List.exists (fun p -> p.mode = `Remaining) accepted then
          self#remaining
        else -1
      in
      self#run_callbacks
        ~wants:(fun p ->
          (not p.executed)
          && (reached_end p || p.mode = `Remaining || p.position () <= elapsed))
        ~prepare:(fun accepted -> (remaining accepted, metadata ()))
        on_position
        (fun p (rem, m) ->
          match p.mode with
            | `Elapsed -> execute p ~pos:(Frame.seconds_of_main elapsed) m
            | `Remaining when reached_end p || (0 <= rem && rem <= p.position ())
              ->
                execute p ~pos:(Frame.seconds_of_main rem) m
            | `Remaining -> ())

    method private instrumented_generate_frame =
      let watched = watchers <> [] in
      let watch_time () = if watched then Unix.gettimeofday () else 0. in
      let start_time = watch_time () in
      self#run_callbacks ~prepare:ignore on_before_frame (fun fn () ->
          fn _cache);
      let buf = self#normalize_video_content self#generate_frame in
      Atomic.incr remaining_epoch;
      self#run_callbacks
        ~prepare:(fun _ -> { frame = buf; cache = _cache })
        on_after_frame
        (fun fn payload -> fn payload);
      let end_time = watch_time () in
      let length = Frame.position buf in
      (* An empty frame without track mark, e.g. from a buffered input that
         just ran dry, would carry inserted metadata nowhere: it waits for the
         next frame. *)
      let pending_metadata =
        if length = 0 && Frame.track_marks buf = [] then None
        else Atomic.exchange insert_metadata None
      in
      let buf =
        match (pending_metadata, Frame.track_marks buf) with
          | Some (override, new_track, m), _ ->
              let existing =
                Option.value ~default:Frame.Metadata.empty
                  (Frame.get_metadata buf 0)
              in
              (* When [override] is false, the frame's own metadata wins: we are
                 replaying metadata to announce what is playing and the source
                 itself is authoritative about that. *)
              let m =
                if override then Frame.Metadata.append existing m
                else Frame.Metadata.append m existing
              in
              let buf = Frame.add_metadata buf 0 m in
              if new_track then Frame.(add_track_mark (drop_track_marks buf)) 0
              else buf
          | None, p :: _ :: _ ->
              self#log#important
                "Source created multiple tracks in a single frame! Sub-frame \
                 tracks are not supported and are merged into a single one..";
              Frame.add_track_mark (Frame.drop_track_marks buf) p
          | _ -> buf
      in
      let has_track_mark =
        match self#split_frame buf with
          | buf, Some new_track ->
              if 0 < elapsed then self#on_position ~end_of_track:true buf;
              elapsed <- 0;
              if self#reset_last_metadata_on_track then self#clear_last_metadata;
              let rearm p () = p.executed <- false in
              self#run_callbacks ~prepare:ignore on_position rearm;
              self#on_position ~end_of_track:false new_track;
              true
          | buf, None ->
              self#on_position ~end_of_track:false buf;
              false
      in

      (* Executing track mark and metadata callbacks is tricky.
         - We want to preserve the order with which they are registered.
         - We want to execute track marks even without metadata.

      First: execute both kind of callback using the metadata from the frame: *)
      let metadata = Frame.get_all_metadata buf in
      List.iter
        (fun (p, m) ->
          self#log#debug
            "generate_frame: got metadata at position %d: calling handlers..." p;
          let is_on_track =
            match last_metadata with
              | Some (p', _)
                when (not on_track_called) && has_track_mark && p = p' ->
                  self#log#debug "calling on_track handlers..";
                  on_track_called <- true;
                  true
              | _ -> false
          in
          self#run_callbacks ~prepare:ignore on_metadata (fun cb () ->
              match cb with
                | `Metadata fn -> fn m
                | `Track fn when is_on_track -> fn m
                | `Track _ -> ()))
        metadata;

      (* Then, if we have a track mark but no metadata, executed the on_track callbacks. *)
      if has_track_mark && not on_track_called then self#execute_on_track buf;
      self#iter_watchers (fun w ->
          w.generate_frame ~start_time ~end_time ~length ~has_track_mark
            ~metadata);
      buf
  end

(** Entry-point sources, which need to actively perform some task. *)
and virtual active_operator ?stack ?clock ~name sources =
  object (self)
    inherit operator ?stack ?clock ~name sources
    method! source_type : source_type = `Active (self :> active)

    (** Do whatever needed when the latency gets too big and is reset. *)
    method virtual reset : unit
  end

(** Shortcuts for defining sources with no children *)

and virtual source ?stack ?clock ~name () =
  object
    inherit operator ?stack ?clock ~name []
  end

class virtual active_source ?stack ?clock ~name () =
  object
    inherit active_operator ?stack ?clock ~name []
  end

(* Delivers one stream out of successive sources. A frame stops where the
   track of the source it reads ends: what comes next is decided when the
   reader goes on, in the next segment of the tick. [choose_next_source] is
   told whether the stream is at such a boundary.

   [next_entry] is asked when the track of the source being read ends, before
   anything else is chosen, and says how the data that follows is entered.
   [`Track] ends the operator's own track there. *)
class virtual generate_from_multiple_sources () =
  object (self)
    method virtual private next_entry : entry
    method virtual empty_frame : Frame.t
    method virtual private execute_on_track : Frame.t -> unit
    method virtual reset_last_metadata_on_track : bool
    method virtual clear_last_metadata : unit
    method virtual log : Log.t
    method virtual id : string
    method virtual clock : Clock.t

    (* The track of the last source read ended or was aborted. *)
    val mutable at_boundary = false

    (* Stated at the last track end, applied to the next sample. *)
    val mutable entry : entry option = None

    method private end_track =
      at_boundary <- true;
      entry <- Some `Track

    method virtual private choose_next_source : boundary:bool -> bool

    method private can_generate_frame =
      self#choose_next_source ~boundary:at_boundary

    val mutable current_source = None
    method virtual private enter_chosen_source : source option

    (* Set when the user moved on from the source it was reading: what it
       chooses next is another source even when it is the same object. *)
    val mutable left_source = false

    (* Called while the source left is still the one the user reads: how what
       follows is entered is settled before the user moves. *)
    method private leave_source =
      if current_source <> None && entry = None then
        entry <- Some self#next_entry;
      current_source <- None;
      at_boundary <- false;
      left_source <- true

    (* The data of [frame] up to where its first track ends: a mark past its
       first sample, the one stated at its end included. *)
    method private first_track frame =
      match List.filter (fun p -> 0 < p) (Frame.track_marks frame) with
        | [] -> (frame, false)
        | marks ->
            (Frame.sub frame 0 (List.fold_left Int.min max_int marks), true)

    method private begin_track buf =
      if self#reset_last_metadata_on_track then self#clear_last_metadata;
      self#execute_on_track buf;
      buf

    method private enter entry buf =
      match (entry, Frame.track_marks buf) with
        | `Continue, _ -> Frame.drop_track_marks buf
        | `Track, 0 :: _ | `As_is, 0 :: _ -> self#begin_track buf
        | `Track, _ -> self#begin_track (Frame.add_track_mark buf 0)
        | `As_is, _ -> buf

    val mutable generated_end : segment_end = `Late

    (* A frame left short by the source being read is not the end of ours:
       another source may be chosen when the reader goes on. *)
    method private frame_end frame : segment_end =
      match generated_end with
        | (`Track_end | `Pause) as stated -> stated
        | `Late | `Full -> if Frame.is_partial frame then `Pause else `Full

    method private generate_frame =
      match self#enter_chosen_source with
        | Some s when s#is_ready -> self#generate_from s
        | _ ->
            (* What was decided has nothing to deliver after all. *)
            self#log#important "Nothing to deliver from the chosen source.";
            generated_end <- `Late;
            self#empty_frame

    method private generate_from s =
      let same_source =
        match current_source with Some s' -> s == s' | None -> false
      in
      let ended = ref false in
      let buf =
        s#get_partial_frame (fun frame ->
            match Frame.track_marks frame with
              | 0 :: _ when same_source && not at_boundary ->
                  (* The source started a track without having stated the end
                     of the previous one. Nothing of the new track is taken:
                     the boundary is stated here and decided on next. *)
                  ended := true;
                  self#empty_frame
              | _ ->
                  let buf, cut = self#first_track frame in
                  ended := cut;
                  buf)
      in
      let relayed = s#segment_end in
      let ended = !ended || relayed = `Track_end in
      let buf =
        if Frame.position buf = 0 then buf
        else (
          (* A source change nothing stated the end of: a cut into a track, or
             a source that had nothing left. *)
          let unstated =
            (not same_source) && (current_source <> None || left_source)
          in
          left_source <- false;
          let applied =
            match entry with
              | Some entry -> entry
              | None when unstated -> self#next_entry
              | None -> `As_is
          in
          entry <- None;
          at_boundary <- false;
          self#enter applied buf)
      in
      (* The sync source we report was settled before we moved. *)
      if not same_source then Clock.signal_sync_change self#clock;
      current_source <- Some s;
      if ended then (
        let next = self#next_entry in
        at_boundary <- true;
        entry <- Some next;
        generated_end <- (if next = `Track then `Track_end else `Pause))
      else generated_end <- (if relayed = `Pause then `Pause else `Late);
      buf
  end
