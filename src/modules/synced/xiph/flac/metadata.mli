(** FLAC's metadata blocks. *)

(** [block_size] is given when it is the same for all frames, and [content] is
    the block as it was read. *)
type stream_info = {
  channels : int;
  sample_rate : int;
  bits_per_sample : int;
  total_samples : int option;
  block_size : int option;
  content : string;
}

(** What a stream starts with. *)
val marker : string

(** Size of a block's header. *)
val header_length : int

val stream_info_length : int

(** [parse_header data offset] is the block's type, whether it is the last one,
    and the length of its content. *)
val parse_header :
  string -> int -> [ `Stream_info | `Comments | `Other | `Invalid ] * bool * int

(** From a block's content, or [None] when it cannot be a stream's. *)
val parse_stream_info : string -> int -> stream_info option

val stream_header : stream_info -> string
