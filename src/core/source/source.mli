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

(** A source can be: passive, active or output. Active sources and outputs are
    animated on each clock cycle. Output are kept around until they are manually
    shutdown. Active and passive sources can be garbage collected if they are
    not connected to any output. The [output] method is called on each clock
    cycle on active sources and outputs. The [reset] method is called when there
    is too much latency. *)
type active = < id : string ; reset : unit ; output : unit >

type source_type = [ `Passive | `Active of active | `Output of active ]

exception Unavailable

type self_sync = Source_sync.t

(** Why a source's data stops where it does in a cycle. [`Pause]: the track goes
    on, and the source must be asked again before it produces more. *)
type segment_end = [ `Full | `Track_end | `Pause | `Late ]

(** Whether a source that ended its segment this way produces more in this cycle
    when asked again. *)
val asks_again : segment_end -> bool

(** How the first sample that follows a track end is delivered: beginning a
    track, continuing the current one, or as the source gives it. *)
type entry = [ `Track | `Continue | `As_is ]

module Per_cycle = Per_cycle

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

(** Callbacks executed when computing frames. *)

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

(** The [source] use is to send data frames through the [get] method. *)
class virtual source :
  ?stack:Pos.t list ->
  ?clock:Clock.t ->
  name:string ->
  unit ->
object
  method private mutable_lock : 'a 'b. ('a -> 'b) -> 'a -> 'b
  method private atomic_lock : 'a 'b. ('a -> 'b) -> 'a -> 'b

  (** {1 Naming} *)

  (** Identifier of the source. *)
  method id : string

  method set_id : ?force:bool -> string -> unit

  (** Position in script *)
  method pos : Pos.Option.t

  method stack : Pos.t list
  method set_stack : Pos.t list -> unit
  method stack_unifier : Pos.t list Unifier.t

  (** {1 Source characteristics} *)

  (** If [false], [is_ready] should always return [true]. *)
  method virtual fallible : bool

  (** The source type. Defaults to [`Passive] *)
  method source_type : source_type

  (** Explicit composition tag. `` `Passthrough `` means "inherit". Use
      [resolved_composition] for the fully resolved tag. *)
  method composition : [ `File | `Live | `Passthrough ]

  (** Set the composition tag. *)
  method set_composition : [ `File | `Live | `Passthrough ] -> unit

  (** Resolved composition tag: the explicit tag when there is one, else the tag
      of [effective_source], else `` `File `` when all children are, else ``
      `Live ``. *)
  method resolved_composition : [ `File | `Live ]

  (** Remove the given source from the list of controlled sources. For advanced
      use only! *)
  method release_source : source -> unit

  (** [true] if the source needs to be animated on each clock tick. *)
  method active : bool

  (** {1 Init/shutdown} *)

  (** Register a callback to be executed when source shuts down. *)
  method on_sleep : (unit -> unit) -> unit

  (** Register a callback to be executed when the source is collected. *)
  method on_collect : (unit -> unit) -> unit

  (** Same, returning the function that releases the callback. Registrations
      that outlive their registrant have to be released, otherwise they pile up
      on the source for as long as it lives. *)
  method register_on_collect : (unit -> unit) -> unit -> unit

  (** Register a callback a script asked for, returning the function releasing
      it. Registrations are counted per name, and a script piling them up on a
      source it is handed gets warned about the one at fault. *)
  method register_script_callback : string -> (unit -> unit) -> unit -> unit

  (** Script callbacks currently registered, per callback name. *)
  method script_callback_counts : (string * int) list

  (** The clock under which the source will run. *)
  method clock : Clock.t

  (** Does the source provide its own synchronization? Examples: Alsa, AO, SRT
      I/O, etc.. This information is used at the clock level to decide whether
      or not we should synchronize with the CPU clock after producing a frame
      (for [`Auto] clocks). Please note that in the case of multiple sources
      filling the frame with different notion notion of synchronization, there
      is no consistent notion of time or synchronization. In this case (and with
      a [`Auto] clock), we simply decide based on whether there is one
      [self_sync] source or not. This logic should dictate how the method is
      implemented by the various operators. *)
  method virtual private self_sync : self_sync

  (** What other sources read: [self_sync], computed once per streaming cycle.
  *)
  method cached_self_sync : self_sync

  method source_sync : bool -> Clock.Sync_source.t option

  (** Sync source of this source as last settled: at wake-up, at each streaming
      cycle and when the source's own pacing changes. *)
  method source_state : Clock.Sync_source.t option

  (** For a source that paces its stream by itself, while it does: the sync
      source it currently reports, or [None]. The clock reads it at its next
      tick. *)
  method private set_sync_source : Clock.Sync_source.t option -> unit

  (** What [self_sync] is for such a source. *)
  method private dynamic_self_sync : self_sync

  (** What the clock requires of a source: spec/clock.md §14. *)
  method sync_source : Clock.Sync_source.t option

  (** Whether animating the source may block on a peer: a connection, a write to
      a remote server. Its clock is then animated by a thread: spec/pacing.md
      §8. *)
  method blocking_io : bool

  (** Register a callback when wake_up is called. *)
  method on_wake_up : (unit -> unit) -> unit

  (** Same, returning the function that releases the callback. *)
  method register_on_wake_up : (unit -> unit) -> unit -> unit

  (** Register a callback called on every activation, i.e. each time [wake_up]
      is called, not just the first one. *)
  method on_activation : (unit -> unit) -> unit

  (** Called when the source must be ready. Each call to [wake_up] must be
      matched by a corresponding call to [sleep] with the returned activation to
      allow the source to sleep and be collected. Can be called multiple times
  *)
  method wake_up : Clock.source -> Clock.activation

  (** Register a callback when sleep is called. *)
  method on_sleep : (unit -> unit) -> unit

  (** Same, returning the function that releases the callback. *)
  method register_on_sleep : (unit -> unit) -> unit -> unit

  (** Called when the source can release all its resources. Can be called
      concurrently and multiple times. *)
  method sleep : Clock.activation -> unit

  (** Return the list of the source's activations. *)
  method activations : Clock.activation list

  (** Check if a source is up or not. *)
  method is_up : bool

  (** {1 Streaming} *)

  method frame_type : Type.t

  (** This is called when content-type can be computed, i.e. either after frame
      type has been passed from the typing system during `check_eval` or at
      `wake_up` *)
  method content_type_computation_allowed : unit

  method has_content_type : bool

  (** What type of content does this source produce. *)
  method content_type : Frame.content_type

  (** This method fails when content is not PCM. *)
  method private audio_channels : int

  method private samplerate : float
  method private video_dimensions : int * int

  (** A buffer that can be used by the source. *)
  method buffer : Generator.t

  method private generate_video :
    ?create:(pos:int -> width:int -> height:int -> unit -> Video.Canvas.image) ->
    field:Frame.Fields.field ->
    int ->
    Content.Video.data

  method last_image : Frame.Fields.field -> Video.Canvas.image

  method private nearest_image :
    pos:int ->
    last_image:Video.Canvas.image ->
    Content.Video.data ->
    Video.Canvas.image

  (** An empty frame that can be used by the source. *)
  method empty_frame : Frame.t

  (** An empty frame with a track mark. *)
  method end_of_track : Frame.t

  (** Main ticks left in the current track, -1 when unknown, computed at most
      once before and once after the source produces in a streaming cycle. *)
  method remaining : int

  method virtual private compute_remaining : int

  (* Elapsed time since the last track mark. *)
  method elapsed : int

  (* Estimated total duration of the current track. -1=unknown. *)
  method duration : int

  (** Return the source effectively used to seek. Used by the muxer to determine
      if there is a unique seeking source. Should return [self] if there isn't
      such a unique source. *)
  method virtual effective_source : source

  (** [self#seek_ticks x] skips [x] main ticks. returns the number of ticks
      actually skipped. By default it always returns 0, refusing to seek at all.
      That method may be called from any thread, concurrently with [#get_frame],
      so they should not interfere. *)
  method seek : int -> int

  (** [seek] as a script or a server command asks for it: at once, or, before
      the source has produced in the running streaming cycle, once it has, the
      caller waiting without holding the cycle up.

      On a clock's animator outside [Scheduler.run_parkable], where waiting
      would hold the cycle up, it seeks nothing and returns 0. *)
  method request_seek : int -> int

  (** The source's last metadata. *)
  method last_metadata : (int * Frame.metadata) option

  method clear_last_metadata : unit
  method reset_last_metadata_on_track : bool
  method set_reset_last_metadata_on_track : bool -> unit

  (** Register a server command. The command is registered when the source wakes
      up under its own id as namespace and deregistered when it goes down. *)
  method register_command :
    ?usage:string -> descr:string -> string -> (string -> string) -> unit

  (** Register a callback to be called when computing frames. *)
  method on_frame : on_frame -> unit

  (** Same, returning the function that releases the callback. *)
  method register_on_frame : on_frame -> unit -> unit

  (** These two are used by [generate_from_multiple_sources] and should not be
      used otherwise. *)
  method private execute_on_track : Frame.t -> unit

  method private set_last_metadata : Frame.t -> unit

  (** Insert a metadata at the beginning of the new frame. Also add a track mark
      when [new_track] is [true]. When [override] is [false], metadata that the
      source provides itself takes precedence over the inserted one. *)
  method insert_metadata :
    ?override:bool -> new_track:bool -> Frame.metadata -> unit

  (** Sources must implement this method. It should return [true] when the
      source can produce data during the current streaming cycle. *)
  method virtual private can_generate_frame : bool

  (** [per_cycle settled compute] is [compute ()] the first time it is read in a
      streaming cycle, and that same value until the cycle ends. The source
      releases the value when the cycle ends and when the next one opens. *)
  method private per_cycle : 'a. 'a Per_cycle.t -> (unit -> 'a) -> 'a

  (** [Callbacks.run], with the callbacks frozen for the running streaming
      cycle, if any. *)
  method private run_callbacks :
    'a 'payload.
    ?wants:('a -> bool) ->
    prepare:('a list -> 'payload) ->
    'a Callbacks.t ->
    ('a -> 'payload -> unit) ->
    unit

  method on_before_streaming_cycle : (unit -> unit) -> unit
  method on_after_streaming_cycle : (unit -> unit) -> unit
  method private before_streaming_cycle : unit
  method private after_streaming_cycle : unit

  (** Sources must implement this method. It should return the data produced
      during the current streaming cycle. Sources are responsible for producing
      as much data as possible, up-to the frame size setting. *)
  method virtual private generate_frame : Frame.t

  (** This method is based on [can_generate_frame] and has the same value
      through the whole streaming cycle. It can be asked from any thread:
      outside the streaming thread it opens no cycle and gives the answer of the
      last one. *)
  method is_ready : bool

  (** If the source is ready, this method computes the frame generated by the
      source during the current streaming cycle. Returned value is cached and
      should be the same throughout the whole streaming cycle. *)
  method get_frame : Frame.t

  (** This method passes the frame returned by [#get_frame] to the given callback.
           The callback should return the portion of the frame (of the form: [start, end))
           that was effectively used. This method is used when a consumer of the source's data
           only uses an initial chunk of the frame. In this case, the remaining data is cached
           whenever possible and returned during the next streaming cycle. Final returned value
           is the same as the partial chunk returned from the callback for easy method call chaining.

           Calling this method is equivalent to doing: {[
             let frame = Frame.slice source#peek_frame len in
             source#consumed (Frame.position frame);
             frame
           ]} *)
  method get_partial_frame : (Frame.t -> Frame.t) -> Frame.t

  (** Check a frame without consuming any of its data. *)
  method peek_frame : Frame.t

  (** Marks how much of the data last served a reader used. *)
  method consumed : int -> unit

  (** Marks the position in the frame up to which a reader used this source's
      data, for a relay passing on its readers' use. *)
  method consumed_up_to : int -> unit

  (** Where, in the frame, the data last served starts. *)
  method private served_from : int

  (** Whether the source keeps what no reader used at the end of a tick. A relay
      that only passes on what the source it wraps delivers answers [false]:
      that source keeps it. *)
  method private holds_unused : bool

  (** Drops what was produced and not used by any reader. For a source whose
      current track is aborted. *)
  method private discard_held : unit

  (** Asks for the current track to be aborted. Safe from any thread and from a
      callback of the streaming cycle: [abort_track] is called by the streaming
      thread once the running cycle is over. *)
  method request_abort : unit

  (** Whether the source never ends a track on its own: an endless tone or
      silence. Such a source composes as a live one. *)
  method endless : bool

  (** Whether the source will never deliver again. Declared by the source, never
      deduced from its having nothing to deliver now. *)
  method exhausted : bool

  (** What the source produced and no reader used yet. A source holding data is
      not exhausted. *)
  method private held : int

  (** Why the data produced in this streaming cycle stops where it does.
      Declared by the source: a short frame alone does not say it. *)
  method segment_end : segment_end

  method private frame_end : Frame.t -> segment_end

  (** Called from [generate_frame] to state where the data it returns ends, when
      the source knows it from what it read. [None], the default for each
      generation, leaves it to [frame_end]. *)
  method private state_segment_end : segment_end option -> unit

  (** This method requests a specific field of the frame that can be mutated. It
      is used by a consumer of the source that will modify the source's data
      (e.g. [amplify]). The source will do its best to minimize data copy
      according to the streaming context. Typically, if there is only one
      consumer of the source's data, it should be safe to pass its data without
      copying it. *)
  method get_mutable_content : Frame.field -> Content.data

  (** This method is the same as [#get_mutable_content] but returns a full frame
      with the requested mutable field included. *)
  method get_mutable_frame : Frame.field -> Frame.t

  (** By convention, frames produced during the streaming cycle can only have at
      most one track mark. In case of multiple track marks (which most likely
      indicate a programming problem), all subsequent track marks past the first
      one are dropped.

      This function returns a pair: [(initial_frame, new_track option)] of an
      initial frame and, if a track mark is present in the frame, the optional
      portion of the frame contained after this track mark.

      This method can be used to implement operations that should be aware of
      new tracks. *)
  method private split_frame : Frame.t -> Frame.t * Frame.t option

  (** This method is a convenience function to set some data. It returns the
      frame produced by the source during the current streaming cycle with the
      given field data replaced by the data passed to the function with length
      set as the frame's length. *)
  method set_frame_data :
    Frame.field ->
    (?offset:int -> ?length:int -> 'a -> Content.data) ->
    'a ->
    Frame.t

  (** Where, in the current tick, the data produced so far ends, without
      producing or consuming any. [0] outside a streaming cycle. Safe to read
      from any thread. *)
  method produced_position : int

  (** Various information related to the current frame. *)

  method frame_position : int
  method frame_audio_position : int
  method frame_has_track_mark : bool
  method frame_track_mark : int option
  method frame_metadata : (int * Frame.Metadata.t) list

  (** Tells the source to end its current track. *)
  method virtual abort_track : unit

  (** {1 Utilities} *)

  method log : Log.t
  method add_watcher : watcher -> unit
end

(* Entry-points sources, which need to actively perform some task. *)
and virtual active_source :
  ?stack:Pos.t list ->
  ?clock:Clock.t ->
  name:string ->
  unit ->
object
  inherit source

  (** Do whatever needed when the latency gets too big and is reset. *)
  method virtual reset : unit

  method virtual output : unit
end

(* This is for defining a source which has children *)
class virtual operator :
  ?stack:Pos.t list ->
  ?clock:Clock.t ->
  name:string ->
  source list ->
object
  inherit source
end

(* Most usual active source: the active_operator, pulling one source's data
   and outputting it. *)
class virtual active_operator :
  ?stack:Pos.t list ->
  ?clock:Clock.t ->
  name:string ->
  source list ->
object
  inherit active_source
end

(** Delivers one stream out of successive sources. A frame stops where the track
    of the source it reads ends; what comes next is decided when the reader goes
    on. [choose_next_source] is told whether the stream is at such a boundary:
    nothing chosen yet, or the track of the last source read ended or was
    aborted. [next_entry] is asked when the track of the source being read ends,
    before anything else is chosen, and says how the data that follows is
    entered; [`Track] ends the operator's own track there. *)
class virtual generate_from_multiple_sources : unit -> object
  method virtual private next_entry : entry
  method virtual empty_frame : Frame.t
  method virtual private execute_on_track : Frame.t -> unit
  method virtual log : Log.t
  method virtual id : string
  method virtual clock : Clock.t
  method private frame_end : Frame.t -> segment_end

  (** States that the current track is over, on an abort. *)
  method private end_track : unit

  (** States that the user moves on from the source it was reading. What it
      chooses next is another source, even when it is the same object. To be
      called before the user forgets the source it leaves. *)
  method private leave_source : unit

  method private can_generate_frame : bool

  (** Whether there is something to read from here. A probe: it decides and
      commits nothing. *)
  method virtual private choose_next_source : boundary:bool -> bool

  (** The source to read, asked when the frame is produced: the user commits the
      decision of its last probe here. *)
  method virtual private enter_chosen_source : source option

  method private generate_frame : Frame.t
  method virtual reset_last_metadata_on_track : bool
  method virtual clear_last_metadata : unit
end
