(** The good frames of an input, one after the other. *)

type t

(** [offset] is the frame's place in the input, and [position] that of its first
    sample in the stream. *)
type frame = { offset : int; position : int; samples : float array array }

val create : Metadata.stream_info -> t

(** The next good frame, or [None] at the end of the input. [codec] runs the
    calls to libFLAC, and nothing that reads the input. *)
val next :
  t ->
  codec:
    ((unit -> [ `Frame of float array array * int | `Short | `Damaged ]) ->
    [ `Frame of float array array * int | `Short | `Damaged ]) ->
  Input.window ->
  frame option

(** What was dropped since the last call: [`Cut] when it could be one frame that
    the end of the input cuts short. *)
val take_damage : t -> [ `None | `Cut | `Damaged ]

val close : t -> unit
