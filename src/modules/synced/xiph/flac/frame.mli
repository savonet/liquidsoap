(** FLAC's frame headers. *)

(** [block_size] is how many samples the frame gives, and [position] that of the
    first one. *)
type header = { block_size : int; position : int }

(** No header is longer than this, in bytes. *)
val max_header : int

(** [`No] for anything but a header that agrees with the stream's. *)
val parse :
  Metadata.stream_info ->
  get:(int -> int) ->
  length:int ->
  [ `Header of header | `No | `Short ]

val parse_string :
  Metadata.stream_info -> string -> [ `Header of header | `No | `Short ]

(** [crc_16 crc byte] goes on by one byte. Over a whole frame, from 0, it gives
    0. *)
val crc_16 : int -> int -> int
