(** Life: what takes a clock from stopped to started and back, and what ticks it
    (spec/clock.md).

    A clock starts through [start_clock]: explicitly ([start]), from the start
    pass that follows script code ([start_pass], [start_scope],
    [application_start]), or as the sub-clock of a started parent ([start_sub],
    [register]). Starting creates the run and, for a clock that is not passive,
    spawns its animator.

    The animator runs [loop] under the handler of [animated]: [run_tick], then
    [Pacing.between_ticks], until the clock stops or has no work. A passive
    clock has no animator. Its controller calls [tick], and each tick of its
    parent prepares it and cleans it up ([prepare], [cleanup]).

    A stop takes two steps. [stop_clock] moves the clock to stopping and wakes
    its loop. [wind_down] then runs on whatever ticks the clock, at the end of
    its loop or of its tick: it puts the outputs to sleep, returns the sources
    to pending, stops the sub-clocks and hands a failure to the policy.

    [register] and [deregister] count the operators that hold a sub-clock. The
    first registration starts it under a started parent, and the last
    deregistration stops it. *)

open Settings
open Status
open Event
open State
open Activation
open Pacing

let failure_policy : (t -> failure -> unit) Atomic.t =
  Atomic.make (fun _ _ -> ())

let set_failure_policy policy = Atomic.set failure_policy policy

let cannot_start ~force c =
  if state c <> `Stopped then Some `Not_stopped
  else if Atomic.get global_stop then Some `Global_stop
  else if not (force || Atomic.get application_started) then
    Some `Application_not_started
  else if
    not
      (force || c.sync_mode = `Passive
      || List.exists
           (fun (s : source) -> role s = `Output)
           (Atomic.get c.pending))
  then Some `No_output
  else None

let slowest () = { duration = Time.zero; culprit = None }
let new_span since = { mark = no_figures; since; longest = slowest () }

(* The state of a new run, with its stream anchored at the current time. *)
let new_streaming ~force c =
  let default_time_source = Atomic.get Sync_source.default in
  let real_time = Time.now () in
  {
    frame_size = Lazy.Mutexed.force Frame.size;
    main_rate = Lazy.Mutexed.force Frame.main_rate;
    forced = force;
    default_time_source;
    ticks = Atomic.make 0;
    m = Mutex.create ();
    outputs = Atomic.make [];
    animated = Sources.create 8;
    animated_sources = Queues.WeakQueue.create ();
    passive = Queues.WeakQueue.create ();
    removals = Atomic.make [];
    dirty = Atomic.make false;
    on_tick = Atomic.make [];
    after_tick = Atomic.make [];
    after_segment = Atomic.make [];
    segment_requested = Atomic.make false;
    any_ready = false;
    sync_changed = Atomic.make false;
    reading_position = Atomic.make 0;
    animator = Atomic.make None;
    pace =
      Atomic.make
        {
          time_source = default_time_source;
          offset = default_time_source.now ();
          followed = None;
        };
    tracked = Atomic.make None;
    blocking = Atomic.make false;
    sub_blocking = Atomic.make 0;
    parker = Parker.create ();
    interrupt_wait = Atomic.make ignore;
    activity = Atomic.make `Idle;
    life = Atomic.make no_figures;
    recent = Atomic.make None;
    changes_applied = 0;
    failing = None;
    unblocked_at = None;
    last_unblocked = None;
    leased = false;
    worker_since = real_time;
    last_long_tick = None;
    warning = new_span None;
    window = new_span (Some real_time);
  }

(* Runs and clears one-shot callbacks, in registration order. *)
let take_callbacks callbacks =
  List.iter
    (fun fn ->
      stop_check ();
      fn ())
    (List.rev (Atomic.exchange callbacks []))

let note_slowest slowest ~duration ~name =
  if Time.(duration > slowest.duration) then begin
    slowest.duration <- duration;
    slowest.culprit <- name
  end

(* Has a source produce its frame of the tick, then runs [after] on it, and
   times both. *)
let animate c st ~tick_slowest ?(after = ignore) (source : source) member =
  if not (Atomic.get member.removed) then begin
    let started = Time.now () in
    source_error c st source (fun () ->
        Option.iter (fun (a : active) -> a#output) (active source);
        after source);
    note_slowest tick_slowest
      ~duration:Time.(now () - started)
      ~name:(Some source#id)
  end

(* Closes the statistics window once it is full. *)
let roll_window st real_time =
  if elapsed ~at:real_time st.window.since window_length then begin
    let life = Atomic.get st.life in
    Atomic.set st.recent (Some (span_figures st.window life));
    restart_span st.window ~mark:life ~since:real_time
  end

(* Adds a finished tick to the figures, and logs a long one. *)
let update_statistics c st ~started ~tick_slowest =
  let real_time = Time.now () in
  let duration = Time.(real_time - started) in
  let name = tick_slowest.culprit in
  note_slowest st.warning.longest ~duration ~name;
  note_slowest st.window.longest ~duration ~name;
  update_figures st (fun figures ->
      let longest = Time.(duration > figures.longest_tick) in
      {
        figures with
        ticks = figures.ticks + 1;
        producing = Time.(figures.producing + duration);
        longest_tick = (if longest then duration else figures.longest_tick);
        slowest_source = (if longest then name else figures.slowest_source);
      });
  roll_window st real_time;
  let waits_in_tick =
    match (Atomic.get st.pace).followed with
      | Some { Sync_source.pacing = `Self_paced } -> true
      | _ -> false
  in
  if
    Time.(duration > of_seconds conf_time_box#get)
    && (Atomic.get st.life).ticks > 1
    && (not waits_in_tick)
    && elapsed ~at:real_time st.last_long_tick
         (Time.of_seconds conf_log_delay#get)
  then begin
    st.last_long_tick <- Some real_time;
    emit c (Long_tick { duration; slowest_source = name })
  end

(* Logs a failure and hands it to the policy, unless the application is
   stopping. *)
let report_failure c failure =
  emit c (Failure failure);
  if not (Atomic.get global_stop) then
    quietly c "reporting a failure" (fun () ->
        (Atomic.get failure_policy) (handle c) failure)

(* A stop can land between two ticks of a passive clock, after its reader opened
   a cycle on its sources: they close it here, or would find it still open in
   the next run and deliver nothing. No run follows a global stop. *)
let close_tick c st =
  let run callbacks =
    List.iter
      (quietly c "closing a tick")
      (List.rev (Atomic.exchange callbacks []))
  in
  if not (Atomic.get global_stop) then begin
    run st.after_segment;
    Atomic.set st.sync_changed false;
    run st.after_tick
  end

(* Takes a stopping clock to stopped: its tick is closed, outputs sleep, sources
   return to pending, sub-clocks stop, and a failure is reported. *)
let rec wind_down c =
  Transition.run (fun () ->
      match lifecycle c with
        | `Stopping (st, reason) -> (
            let subs = Atomic.get c.subs in
            close_tick c st;
            List.iter
              (fun o -> quietly c "putting an output to sleep" o.sleep)
              (Atomic.get st.outputs);
            let held =
              Mutex.protect st.m (fun () ->
                  let outputs =
                    List.map (fun o -> o.source) (Atomic.get st.outputs)
                  in
                  Atomic.set st.outputs [];
                  Sources.reset st.animated;
                  Queues.WeakQueue.flush_elements st.passive
                  @ Queues.WeakQueue.flush_elements st.animated_sources
                  @ outputs)
            in
            let removed = Atomic.get st.removals in
            List.iter
              (fun source ->
                if not (List.memq source removed) then add_pending c source)
              held;
            Atomic.set st.on_tick [];
            Atomic.set st.after_tick [];
            Atomic.set st.after_segment [];
            Atomic.set st.segment_requested false;
            Atomic.set st.sync_changed false;
            List.iter
              (fun { sub } ->
                quietly c "stopping a sub-clock" (fun () ->
                    stop_clock (get sub) `Parent_stopped))
              subs;
            if Atomic.get st.blocking then tell_parent c false;
            (* A callback above may have given the stop a reason that takes
               precedence. *)
            let reason =
              match lifecycle c with
                | `Stopping (_, latest) -> latest
                | _ -> reason
            in
            Atomic.set c.state (`Stopped reason);
            if is_top_level c then Registry.wait c;
            emit c
              (Stop
                 {
                   reason;
                   ticks = Atomic.get st.ticks;
                   stream_time = stream_time st;
                 });
            match reason with
              | `Failed failure -> report_failure c failure
              | _ -> ())
        | _ -> ())

(* Asks a clock to stop and wakes its loop; a passive clock outside a tick is
   wound down here. *)
and stop_clock c reason =
  Transition.run (fun () ->
      if request_stop c reason then begin
        Option.iter interrupt (streaming c);
        if c.sync_mode = `Passive && not (Atomic.get c.ticking) then wind_down c
      end)

let stop t = stop_clock (get t) `Requested

let fail c st error backtrace =
  ignore (request_stop c (`Failed { error; backtrace; source = st.failing }))

(* Runs [fn] on the run of a passive clock, as the only tick or activation in
   progress; an error fails the clock.

   [ticking] is raised before the state is read, and [stop_clock] reads it
   after changing the state: one of the two winds the clock down. *)
let exclusively c ~what fn =
  if Atomic.exchange c.ticking true then
    invalid_arg ("Clock." ^ what ^ ": a tick of this clock is in progress");
  Fun.protect
    ~finally:(fun () ->
      Atomic.set c.ticking false;
      if state c = `Stopping then wind_down c)
    (fun () ->
      let st = started_streaming c in
      try fn st with
        | Stop_signal -> raise Stop_signal
        | error ->
            let backtrace = Printexc.get_raw_backtrace () in
            fail c st error backtrace;
            Printexc.raise_with_backtrace error backtrace)

(* Runs one phase of a tick on each started sub-clock. A sub-clock's own failure
   stops it and is reported there. *)
let each_sub c ~what phase =
  List.iter
    (fun { sub } ->
      let sub = get sub in
      if state sub = `Started then (
        try exclusively sub ~what (phase sub) with
          | Stop_signal -> raise Stop_signal
          | _ -> ()))
    (Atomic.get c.subs)

let rec prepare c st =
  apply_removals c st;
  activate c st;
  pacing_point c st;
  each_sub c ~what:"prepare" prepare;
  (* A sub-clock that found, while preparing, that it blocks or no longer
     does: settled before any source of this tick is animated. *)
  if Atomic.get st.dirty then pacing_point c st

(* Ends the running segment: the sources close it, then the flag they read
   while doing so is lowered. *)
let end_segment st =
  take_callbacks st.after_segment;
  Atomic.set st.sync_changed false

let rec cleanup c st =
  end_segment st;
  take_callbacks st.after_tick;
  apply_removals c st;
  each_sub c ~what:"cleanup" cleanup

(* A source stops its frame where its track ends and decides what comes next
   only once its reader goes on. An output left short there asks for another
   segment: the sources close the one they produced and the outputs are
   animated again, until no output asks. An output does not ask
   after two segments in a row that brought it nothing, which bounds the
   loop. *)
let rec continue_segments ~animate st =
  if Atomic.exchange st.segment_requested false then begin
    end_segment st;
    List.iter (fun o -> animate o.source o.member) (Atomic.get st.outputs);
    continue_segments ~animate st
  end

(* Read in the first segment only, where every animated source has already
   asked for its own readiness: a later segment must not open a cycle on a
   source it does not read. *)
let note_ready c st (source : source) =
  if c.sync_mode = `Unsynced && (not st.any_ready) && source#is_ready then
    st.any_ready <- true

let produce c st ~tick_slowest =
  let animate = animate c st ~tick_slowest in
  let first = animate ~after:(note_ready c st) in
  List.iter (fun o -> first o.source o.member) (Atomic.get st.outputs);
  List.iter (fun (source, member) -> first source member) (active_members st);
  continue_segments ~animate:(fun source member -> animate source member) st;
  take_callbacks st.on_tick;
  stop_check ();
  Atomic.incr st.ticks;
  stop_check ()

(* One tick. The two outer phases reach the sub-clocks, which produce only when
   a source of this clock ticks them during [produce]. *)
let run_tick c st =
  let started = Time.now () in
  Atomic.set st.activity (`Ticking started);
  let tick_slowest = slowest () in
  st.any_ready <- false;
  prepare c st;
  produce c st ~tick_slowest;
  cleanup c st;
  update_statistics c st ~started ~tick_slowest;
  Atomic.set st.activity `Idle

let passive t =
  let c = get t in
  if c.sync_mode <> `Passive then
    invalid_arg "Clock: only a passive clock is ticked by its controller";
  c

(* The caller of [tick] is the streaming thread of a passive clock for as long
   as the tick lasts, unless a clock above it runs the tick. *)
let as_animator c fn st =
  if animating c then fn st
  else
    Effect.Deep.try_with fn st
      {
        effc =
          (fun (type a) (performed : a Effect.t) ->
            match performed with
              | Context ->
                  Some
                    (fun (k : (a, _) Effect.Deep.continuation) ->
                      Effect.Deep.continue k (Some (c, st)))
              | _ -> None);
      }

let tick t =
  let c = passive t in
  exclusively c ~what:"tick" (as_animator c (run_tick c))

(* Activates a passive clock's pending sources outside a tick. *)
let activate_pending t =
  let c = passive t in
  exclusively c ~what:"activate_pending" (as_animator c (activate c))

let has_work c st =
  Atomic.get c.pending <> []
  || Atomic.get st.outputs <> []
  || active_members st <> []

(* The body of a clock's animator: ticks until the clock stops or runs out of
   work, then winds it down. *)
let loop c st () =
  st.worker_since <- Time.now ();
  (try
     while running c && has_work c st do
       run_tick c st;
       between_ticks c st
     done;
     if Atomic.get global_stop then ignore (request_stop c `Global_stop)
     else if not (has_work c st) then ignore (request_stop c `No_sources)
   with
    | Stop_signal -> ignore (request_stop c `Global_stop)
    | error -> fail c st error (Printexc.get_raw_backtrace ()));
  wind_down c

(* Runs [fn] on a new thread or as a scheduler task. *)
let spawn animator fn =
  match animator with
    | `Thread -> Duppy.thread ~priority:`Clock scheduler fn
    | `Task ->
        Duppy.Task.add scheduler
          {
            Duppy.Task.priority = `Clock;
            events = [`Delay 0.];
            handler =
              (fun _ ->
                Duppy.run fn;
                []);
          }

(* Runs the loop under the handler that answers [Context] and moves the loop
   on [Hop].

   A deep handler is part of the continuation, so the loop keeps it when it
   resumes under another animator. The same holds for the handler of the
   effect through which script code registers its callbacks. *)
let animated c st fn () =
  Effect.Deep.match_with
    (fun () -> Script_callback.uncollected fn)
    ()
    {
      retc = Fun.id;
      exnc = raise;
      effc =
        (fun (type a) (performed : a Effect.t) ->
          match performed with
            | Context ->
                Some
                  (fun (k : (a, unit) Effect.Deep.continuation) ->
                    Effect.Deep.continue k (Some (c, st)))
            | Hop animator ->
                Some
                  (fun (k : (a, unit) Effect.Deep.continuation) ->
                    spawn animator (fun () -> Effect.Deep.continue k ()))
            | _ -> None);
    }

(* Starts a clock: new run, id, registry, start event, sub-clocks, then its
   animator. *)
let rec start_clock ~force c =
  Transition.run (fun () ->
      (match cannot_start ~force c with
        | Some reason -> raise (Cannot_start { clock = clock_name c; reason })
        | None -> ());
      let name = clock_name c in
      let st = new_streaming ~force c in
      set_clock_id c name;
      Atomic.set c.state (`Started st);
      if is_top_level c then Registry.run c;
      let animator =
        if c.sync_mode = `Passive then None else Some (wanted_animator c st)
      in
      Atomic.set st.animator animator;
      emit c
        (Start
           {
             top_level = is_top_level c;
             controller =
               (if c.sync_mode = `Passive then Some (string_of_controller c)
                else None);
             sync_mode = c.sync_mode;
             sources =
               List.map
                 (fun (s : source) -> (s#id, role s))
                 (Atomic.get c.pending);
             animator;
           });
      List.iter
        (fun { sub } -> start_sub ~force st (get sub))
        (Atomic.get c.subs);
      Option.iter
        (fun (animator, _) -> spawn animator (animated c st (loop c st)))
        animator)

(* Starts a sub-clock that can start, and counts it on the parent's run if it
   blocks. *)
and start_sub ~force parent sub =
  (try start_clock ~force sub with Cannot_start _ -> ());
  match streaming sub with
    | Some st when Atomic.get st.blocking ->
        Atomic.incr parent.sub_blocking;
        Atomic.set parent.dirty true
    | _ -> ()

let start ?(force = false) t = start_clock ~force (get t)

(* A clock stopped for another reason stays stopped until it is started
   explicitly, although it still has its outputs. *)
let starts_by_itself c =
  match lifecycle c with
    | `Stopped (`Never_started | `No_sources) -> true
    | _ -> false

(* A start that fails hands the clocks not started yet to the next pass. *)
let rec start_clocks = function
  | [] -> ()
  | c :: rest as remaining ->
      if c.sync_mode <> `Passive && starts_by_itself c then (
        try start_clock ~force:false c with
          | Cannot_start _ -> ()
          | error ->
              let backtrace = Printexc.get_raw_backtrace () in
              List.iter Registry.candidate remaining;
              Printexc.raise_with_backtrace error backtrace);
      start_clocks rest

(* Examines the clocks that joined [waiting] or got a source since the last
   pass, and returns how many. *)
let start_pass () =
  let clocks = Registry.take_candidates () in
  start_clocks clocks;
  List.length clocks

(* Runs [fn], then a start pass for the clocks it created. *)
let start_scope fn =
  let result = fn () in
  ignore (start_pass ());
  result

(* Opens the application to clock starts and runs the first start pass. *)
let application_start () =
  Atomic.set application_started true;
  ignore (Registry.take_candidates ());
  start_clocks (Registry.waiting_clocks ())

(* Sets a sub-clock's registration count, and drops its entry at 0. *)
let set_registrants c sub registrants =
  let others =
    List.filter (fun entry -> get entry.sub != get sub) (Atomic.get c.subs)
  in
  Atomic.set c.subs
    (if registrants > 0 then others @ [{ sub; registrants }] else others)

let registrants c sub =
  match
    List.find_opt (fun entry -> get entry.sub == get sub) (Atomic.get c.subs)
  with
    | Some { registrants } -> registrants
    | None -> 0

(* Counts one more registration of a sub-clock on its parent, and starts it
   under a started parent. *)
let register ~parent sub =
  Transition.run (fun () ->
      let p = get parent in
      let s = get sub in
      (match Atomic.get s.parent with
        | Some own when s.sync_mode = `Passive && get own == p -> ()
        | _ ->
            raise
              (Not_a_sub_clock { clock = clock_name s; parent = clock_name p }));
      set_registrants p sub (registrants p sub + 1);
      match lifecycle p with
        | `Started st when state s = `Stopped -> start_sub ~force:st.forced st s
        | _ -> ())

(* Drops one registration, and stops the sub-clock with the last one. *)
let deregister ~parent sub =
  Transition.run (fun () ->
      let p = get parent in
      match registrants p sub with
        | 0 -> ()
        | count ->
            set_registrants p sub (count - 1);
            if count = 1 then stop_clock (get sub) `Parent_stopped)

let sub_clocks t = List.map (fun { sub } -> sub) (Atomic.get (get t).subs)
