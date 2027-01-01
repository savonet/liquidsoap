(** libFLAC, one frame at a time. Errors of a running encoder are [Failure]. *)

type config = {
  channels : int;
  sample_rate : int;
  bits_per_sample : int;
  compression : int;
}

type picture = { mime_type : string; data : string }
type encoder

val writable_picture : picture -> bool

(** Writes Ogg pages when there is a serial number. The output has the headers
    at once. Raises [Invalid_configuration]. *)
val create_encoder :
  ?serial:int -> comments:Comments.t -> ?picture:picture -> config -> encoder

val encode : encoder -> float array array -> int -> int -> unit

(** Returns the content of the STREAMINFO block, complete. *)
val finish : encoder -> string

(** What was written since the last call. *)
val take_output : encoder -> string

val close_encoder : encoder -> unit

type decoder

val create_decoder : Metadata.stream_info -> decoder

(** [decode decoder header data offset length] is the frame that starts there,
    and its size in bytes. *)
val decode :
  decoder ->
  Frame.header ->
  bytes ->
  int ->
  int ->
  [ `Frame of float array array * int | `Short | `Damaged ]

val close_decoder : decoder -> unit
