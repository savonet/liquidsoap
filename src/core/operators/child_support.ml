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

(** Utility for operators that animate a child source in a dedicated clock, e.g.
    to consume data at a different pace than they produce it ([crossfade],
    [stretch], inline encoders, etc.).

    The child source is wrapped in a [child_output], an output living in the
    child clock: each tick of the child clock makes it process the child's frame
    into a generator (by default, appending it). Operators read from the
    generator and only tick the child clock when they need more data. When
    several operators share a child clock, a tick issued by one of them fills
    the buffers of all of them, so no data is lost.

    A reader on its own can never accumulate: it stops ticking as soon as it has
    a frame worth of data. Readers sharing a child clock, however, must consume
    at converging rates, otherwise the slowest one is fed data it never catches
    up on. Rates may diverge momentarily, e.g. while encoders fill their
    lookahead, so this is caught by bounding each buffer rather than by
    comparing readers: past [conf_max_buffer] of unconsumed data, we raise. *)

type write_payload = [ `Frame of Frame.t | `Flush ]

let conf_child_support =
  Dtools.Conf.void
    ~p:(Clock.Settings.conf#plug "child")
    "Settings related to child clocks, i.e. clocks animating sources depending \
     on a main source such as `crossfade`, `accelerate`, etc."

let conf_max_buffer =
  Dtools.Conf.float
    ~p:(conf_child_support#plug "max_buffer")
    ~d:10.
    "Maximum amount of data (in seconds) that an operator may buffer from its \
     child source before we consider that the operators sharing its child \
     clock consume at diverging rates and raise an error. Raise this value for \
     operators that legitimately produce a lot of data on a single child clock \
     tick."

(** Feed a frame track by track to a processor that holds data back. [segment]
    processes the data between two positions and [end_track] outputs what is
    still held, so that each mark lands where the audio of its track ends. *)
let process_tracks ~segment ~end_track generator frame =
  let start =
    List.fold_left
      (fun start mark ->
        segment start mark;
        end_track ();
        Generator.add_track_mark generator;
        mark)
      0
      (List.sort_uniq compare (Frame.track_marks frame))
  in
  segment start (Frame.position frame)

(** Output wrapping a child source: on each tick of its (child) clock, it
    processes the child's frame into the generator installed by the controlling
    operator. [process_frame] can be overridden to transform the data instead of
    buffering it verbatim (inline encoders, resamplers). *)
class child_output ~clock ~stack src =
  object (self)
    inherit
      Source.active_operator
        ~clock ~stack
        ~name:(Printf.sprintf "%s.child" src#id)
        [src]

    method! source_type = `Output (self :> Source.active)
    val mutable generator = None
    val mutable owner = src#id

    method set_generator ~owner:id gen =
      owner <- id;
      generator <- Some gen

    val mutable process_frame : Generator.t -> write_payload -> unit =
      fun generator -> function
        | `Frame frame -> Generator.append generator frame | `Flush -> ()

    method set_process_frame fn = process_frame <- fn

    (* Called when the segment just read ended where the child stated the end
       of its track, also when it held no sample. A reader that must know
       where tracks end is told, and never has to guess it from how much a
       tick brought. *)
    val mutable on_track_end : unit -> unit = fun () -> ()
    method set_on_track_end fn = on_track_end <- fn

    (* Where what was read and not delivered yet ends, whichever reader of the
       child clock asked for the tick. A track end holds until data follows
       it. *)
    val mutable read_end : Source.segment_end = `Late

    method private record_read_end frame =
      if Frame.position frame > 0 || read_end <> `Track_end then
        read_end <- self#segment_end

    (* Called once all that was read is delivered. *)
    method take_read_end =
      let segment_end = read_end in
      read_end <- `Late;
      segment_end

    method flush =
      match generator with
        | Some generator -> process_frame generator `Flush
        | None -> ()

    method output =
      match generator with
        | Some generator when self#is_ready ->
            let frame = self#get_frame in
            self#record_read_end frame;
            if Frame.position frame > 0 then (
              process_frame generator (`Frame frame);
              let max_buffer = conf_max_buffer#get in
              if Frame.main_of_seconds max_buffer < Generator.length generator
              then
                Runtime_error.raise
                  ~pos:(match self#pos with Some p -> [p] | None -> [])
                  ~message:
                    (Printf.sprintf
                       "Operator %s has buffered more than %.02fs of data from \
                        %s. This happens when several operators share a child \
                        clock but consume at diverging rates, which is not \
                        supported. If %s legitimately produces that much data \
                        on a single child clock tick, raise \
                        `settings.clock.child.max_buffer`."
                       owner max_buffer src#id owner)
                  "clock");
            if self#segment_end = `Track_end then on_track_end ()
        | _ -> ()

    (* Latency catch-up, which is what resets active sources, never runs on a
       passive clock, so this is only here to satisfy the output interface.
       Dropping the buffer here would discard data the reader is about to
       consume. *)
    method reset = ()
    method fallible = src#fallible
    method private can_generate_frame = src#is_ready
    method private generate_frame = src#get_frame
    method abort_track = src#abort_track
    method private compute_remaining = src#remaining
    method private self_sync = src#cached_self_sync
    method effective_source = src#effective_source
  end

type child = { clock : Clock.t; output : child_output }

class virtual base ?child_frame_type ~check_self_sync child_val =
  object (self)
    initializer
      if check_self_sync then (
        match (Lang.to_source child_val)#cached_self_sync with
          | `Static, None -> ()
          | _ ->
              raise
                (Error.Invalid_value
                   ( child_val,
                     "This source may control its own latency and cannot be \
                      used with this operator.",
                     [] )))

    method virtual id : string
    method virtual clock : Clock.t
    method virtual pos : Pos.Option.t
    method virtual stack : Pos.t list
    method virtual frame_type : Type.t
    method virtual content_type : Frame.content_type
    method virtual on_before_streaming_cycle : (unit -> unit) -> unit
    method virtual on_wake_up : (unit -> unit) -> unit
    method virtual on_sleep : (unit -> unit) -> unit
    method virtual private self_sync : Source.self_sync
    method virtual source_type : Clock.source_type
    method virtual activations : Clock.activation list
    method virtual wake_up : Clock.source -> Clock.activation
    method virtual private discard_held : unit
    method virtual private state_segment_end : Source.segment_end option -> unit

    method child_clock_controller :
        [ `Other of string * < id : string > ] option =
      None

    val mutable child = None

    method private linked_child =
      match child with Some child -> child | None -> assert false

    method child = self#linked_child.output
    method child_clock = self#linked_child.clock

    (* Generator holding the data processed by [child] and not yet consumed
       by this operator. Created with this operator's content type: the
       default [process_frame] buffers child frames verbatim, transform-style
       users write data of this operator's type. *)
    val mutable child_buffer = Generator.create Frame.Fields.empty
    method child_buffer = child_buffer

    initializer
      let owner =
        Option.map
          (fun (`Other (kind, (owner : < id : string >))) ->
            { Clock.kind; id = owner#id })
          self#child_clock_controller
      in
      let clock =
        Clock.create ~parent:self#clock ?owner ~sync:`Passive
          ~id:(Clock.name self#clock) ()
      in
      (* Built in its passive clock, the output is never a top-level clock that
         another thread's start pass could start. *)
      let output =
        new child_output ~clock ~stack:self#stack (Lang.to_source child_val)
      in
      child <- Some { clock; output };
      let child_frame_type =
        Option.value ~default:self#frame_type child_frame_type
      in
      Typing.(output#frame_type <: child_frame_type);
      Typing.((Lang.to_source child_val)#frame_type <: output#frame_type)

    val mutable child_activation = None

    (* Registration is counted and only held while awake, so that an operator
       created and never woken costs its parent nothing. *)
    initializer
      self#on_wake_up (fun () ->
          Clock.register ~parent:self#clock self#child_clock;
          child_buffer <- Generator.create self#content_type;
          self#child#set_generator ~owner:self#id child_buffer;
          self#child#set_stack self#stack;
          assert (child_activation = None);
          child_activation <- Some (self#child#wake_up (self :> Clock.source)));
      self#on_sleep (fun () ->
          Clock.deregister ~parent:self#clock self#child_clock;
          Option.iter self#child#sleep child_activation;
          child_activation <- None;
          ignore self#child#take_read_end;
          self#child#flush)

    val mutable child_down_ticked = false

    method child_tick =
      child_down_ticked <- false;
      Clock.tick self#child_clock

    (* Outputs sharing the child clock see that the child is down only on a
       tick where it is, which no reader asks for: readers run that tick once
       each time the child goes down. *)
    method child_tick_down =
      if (not child_down_ticked) && Clock.started self#child_clock then (
        self#child_tick;
        child_down_ticked <- true)

    (* Whether [child_get_frame] can still return data: the child may be down
       while we have buffered data left to drain. *)
    method child_is_ready =
      0 < Generator.length child_buffer || self#child#is_ready

    (* What we buffered of the aborted track is dropped with it. When the child
       already ended that track, the buffer holds the start of the next one,
       which is kept, and the child is not aborted. *)
    method abort_track =
      self#discard_held;
      match Generator.remaining child_buffer with
        | track_end when track_end > 0 ->
            Generator.truncate child_buffer track_end
        | _ ->
            Generator.clear child_buffer;
            Generator.add_track_mark child_buffer;
            self#child#abort_track

    (* Return a frame of data from [child_buffer], ticking the child clock
       until enough data is available (or the child cannot produce more).
       [get_partial_frame] can decide to consume less than a full frame, e.g.
       to stop at a track boundary: only the returned frame's length is
       consumed from the buffer. *)
    method child_get_frame ?(get_partial_frame = fun frame -> frame) () =
      let size = Lazy.Mutexed.force Frame.size in
      while self#child#is_ready && Generator.length child_buffer < size do
        self#child_tick
      done;
      (* A buffer holding exactly one frame is the last call as well: once it is
         empty, a child that is down is no longer read. *)
      if Generator.length child_buffer <= size && not self#child#is_ready then
        self#child_tick_down;
      let frame =
        get_partial_frame (Generator.slice ~peek:true child_buffer size)
      in
      Generator.truncate child_buffer (Frame.position frame);
      frame

    (* [child_get_frame] for a [generate_frame] that delivers what it reads. A
       child may find the end of its track by delivering nothing: our data then
       ends as the child's did. *)
    method private deliver_child_frame =
      let frame = self#child_get_frame () in
      let child_end =
        if Generator.length child_buffer = 0 then self#child#take_read_end
        else `Late
      in
      self#state_segment_end
        (if Frame.position frame = 0 then Some child_end else None);
      frame
  end

(** Simple source reading verbatim (or transformed, see
    [child#set_process_frame]) data from a child source running in its own
    clock. *)
class producer ?stack ?child_frame_type ~check_self_sync ~name child_val =
  object (self)
    inherit Source.source ?stack ~name ()
    inherit base ?child_frame_type ~check_self_sync child_val

    (* A report does not cross a child clock: the child's sync source paces
       the child clock, not ours. *)
    method private self_sync = (fst self#child#cached_self_sync, None)
    method fallible = self#child#fallible
    method effective_source = (self :> Source.source)

    method! seek len =
      let gen_len = min (Generator.length self#child_buffer) len in
      Generator.truncate self#child_buffer gen_len;
      if gen_len < len then gen_len + self#child#seek (len - gen_len)
      else gen_len

    method private compute_remaining =
      match Generator.remaining self#child_buffer with
        | -1 -> (
            match self#child#remaining with
              | -1 -> -1
              | r -> r + Generator.length self#child_buffer)
        | r -> r

    method private can_generate_frame = self#child_is_ready
    method private generate_frame = self#deliver_child_frame
  end
