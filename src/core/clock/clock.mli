type activation = < id : string >
type active = < id : string ; reset : unit ; output : unit >
type source_type = [ `Passive | `Active of active | `Output of active ]

(** What a clock requires of a source: spec/clock.md §14.

    The clock wakes an output with the output itself as the requester, and keeps
    the activation until it winds down. *)
type source =
  < id : string
  ; stack : Pos.t list
  ; source_type : [ `Passive | `Active of active | `Output of active ]
  ; wake_up : source -> activation
  ; sleep : activation -> unit
  ; sync_source : Sync_source.t option
  ; blocking_io : bool
  ; is_ready : bool
  ; activations : activation list >

module Settings = Settings
module Status = Status
module Sync_source = Sync_source
module Parker = Parker

type sync_mode = Status.sync_mode

val string_of_sync_mode : sync_mode -> string

(** Raises [Invalid_argument] on anything but [auto], [cpu], [none] and
    [passive]. *)
val sync_mode_of_string : string -> sync_mode

type owner = Status.owner = { kind : string; id : string }
type animator = Status.animator

type failure = Status.failure = {
  error : exn;
  backtrace : Printexc.raw_backtrace;
  source : string option;
}

type stop_reason = Status.stop_reason
type activity = Status.activity
type figures = Status.figures
type reported = { sync_source : string; source : string; stack : Pos.t list }

exception Conflict of { pos : Pos.t option; left : string; right : string }
exception Loop of { pos : Pos.t option; left : string; right : string }

exception
  Controller_conflict of {
    pos : Pos.t option;
    left : string;
    left_controller : string;
    right : string;
    right_controller : string;
  }

exception Sync_error of { clock : string; reported : reported list }

(** The sync error of a clock, or of an operator named in its place, whose
    sources report these distinct sync sources. *)
val sync_error :
  clock:string ->
  (< id : string ; stack : Pos.t list ; .. > * Sync_source.t) list ->
  exn

exception Not_running of string

exception
  Cannot_start of {
    clock : string;
    reason :
      [ `Not_stopped | `Global_stop | `Application_not_started | `No_output ];
  }

exception Not_a_sub_clock of { clock : string; parent : string }

(** Abandons a tick when the application stops. Never an error. *)
exception Stop_signal

(** A source error the user must act on, such as a stream the output cannot
    carry: it fails the clock like any unhandled error and is reported by its
    message alone, without a backtrace. *)
exception Unrecoverable of string

(** A handle. Several handles designate one clock after {!unify}. *)
type t

(** Raises [Invalid_argument] for a passive clock with neither [parent] nor
    [owner], and for any other clock with either. *)
val create :
  ?stack:Pos.t list ->
  ?on_error:(exn -> Printexc.raw_backtrace -> unit) ->
  ?id:string ->
  ?sync:sync_mode ->
  ?parent:t ->
  ?owner:owner ->
  unit ->
  t

val equal : t -> t -> bool
val compare : t -> t -> int
val name : t -> string
val id : t -> string option
val set_id : t -> string -> unit
val sync_mode : t -> sync_mode
val parent : t -> t option

(** Does nothing when the stack is already set. *)
val set_stack : t -> Pos.t list -> unit

(** Raises [Cannot_start]. *)
val start : ?force:bool -> t -> unit

val stop : t -> unit
val started : t -> bool

(** Whether the calling code runs on a clock's animator, inside its loop. Code
    there must never wait for that clock to make progress. *)
val in_animator : unit -> bool

(** Whether the calling code runs on the animator of this clock, which for a
    sub-clock is that of the clock at the top of its tree. *)
val animating : t -> bool

(** [None] unless the clock is stopped. *)
val stop_reason : t -> stop_reason option

(** Starts the clocks that can start, among those that joined [waiting] or got a
    source since the last pass. Returns how many it examined. *)
val start_pass : unit -> int

(** Runs the function, then a start pass unless it raised. *)
val start_scope : (unit -> 'a) -> 'a

val application_start : unit -> unit

(** Sets the global stop, stops every running clock and waits for them, up to
    [clock.shutdown_wait]. *)
val shutdown : unit -> unit

(** Called once per failed clock, after it was wound down. The application
    installs it. A failure after the global stop is set is logged and not
    reported. *)
val set_failure_policy : (t -> failure -> unit) -> unit

val attach : t -> source -> unit
val detach : t -> source -> unit

(** [attach] for a source attached before, which the leak warning does not count
    again. *)
val reattach : t -> source -> unit

val pending : t -> source list

(** [None] on a clock that is not running, like {!time}. *)
val ticks : t -> int option

val time : t -> float option

(** The [Liq_time] implementation that [clock.preferred] names, for callers that
    keep time on their own. *)
val time_implementation : unit -> Liq_time.implementation

(** [ticks], with 0 for a clock that is not running. *)
val tick_count : t -> int

val self_sync : t -> bool

(** Ticks a passive clock. Raises [Not_running], or [Stop_signal] once the
    application stops. *)
val tick : t -> unit

(** Activates the pending sources of a passive clock outside of a tick. *)
val activate_pending : t -> unit

val on_tick : t -> (unit -> unit) -> unit
val after_tick : t -> (unit -> unit) -> unit

(** A tick is produced in one or more segments: a frame that stops at a track
    end is continued in the next segment of the same tick. [after_segment]
    registers a one-shot callback for the end of the running segment. *)
val after_segment : t -> (unit -> unit) -> unit

(** For a source that changed what it reads while the running segment was being
    produced: the sync sources settled when the segment was prepared are out of
    date. Raises a flag that the clock lowers when the segment ends. *)
val signal_sync_change : t -> unit

(** Whether [signal_sync_change] was called for the running segment. Read by
    sources when they close the segment, to refresh their sync source. *)
val sync_changed : t -> bool

(** Where, in the frame it is gathering, the output being animated is. An output
    sets it before it reads its source, and back to [0] after: every source read
    on its behalf is read at that position, and places its data for the tick in
    the frame from there. *)
val set_reading_position : t -> int -> unit

val reading_position : t -> int

(** Asks for another segment in the running tick. For an output whose frame
    stopped short of full at a track end, after it made progress. *)
val request_segment : t -> unit

(** Counted. Raises [Not_a_sub_clock]. *)
val register : parent:t -> t -> unit

val deregister : parent:t -> t -> unit
val sub_clocks : t -> t list

(** Raises [Conflict], [Loop] or [Controller_conflict], and then changes
    nothing. *)
val unify : pos:Pos.t option -> t -> t -> unit

val status : t -> Status.t

(** The clocks of the application, in creation order. *)
val clocks : unit -> t list

val statuses : unit -> Status.t list

module Event = Event

(** Every log event, in structured form. *)
val on_event : (Event.event -> unit) -> unit
