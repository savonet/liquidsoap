(** What encoders, decoders, writers and readers share: their exceptions, and
    the guard of each object.

    Every operation goes through {!run}, {!close} excepted. Calls into a codec
    go through {!codec}, so that an error in there leaves the object failed when
    an exception of a callback does not. *)

exception Invalid_configuration of string
exception Invalid_comment of string
exception Busy
exception Closed
exception Failed
exception Library_error of string

type guard = {
  mutable state : [ `Usable | `Finished | `Failed | `Closed ];
  busy : bool Atomic.t;
}

val guard : unit -> guard

(** Raises [Busy], [Closed] or [Failed] instead of running when it has to. *)
val run : guard -> (unit -> 'a) -> 'a

(** Runs the release once, whatever the number of calls. *)
val close : guard -> (unit -> unit) -> unit

(** Turns the [Failure] stubs raise into [Library_error]. *)
val library : (unit -> 'a) -> 'a

(** As {!library}, and the object is failed after any exception. *)
val codec : guard -> (unit -> 'a) -> 'a

(** [check_samples ~channels data offset length] raises [Invalid_argument]. *)
val check_samples : channels:int -> float array array -> int -> int -> unit

(** [check_range name value minimum maximum] raises [Invalid_configuration]. *)
val check_range : string -> int -> int -> int -> unit
