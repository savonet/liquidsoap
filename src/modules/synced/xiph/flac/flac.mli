(** Native FLAC streams, both ways. FLAC in Ogg is [Flac_ogg]. *)

(** A configuration out of range, or refused by libFLAC. *)
exception Invalid_configuration of string

(** A comment that cannot be written, by its key. *)
exception Invalid_comment of string

(** The object is in use by another call, or by the one that runs this callback.
*)
exception Busy

exception Closed

(** The object had an error, and can only be closed. *)
exception Failed

exception Library_error of string
exception Not_seekable

(** [seek] goes to a position in bytes, and [length] is the whole input's. *)
type seekable = Input.seekable = { seek : int -> unit; length : unit -> int }

(** [read buffer offset length] is as [Unix.read]: 0 is the end. It is given at
    byte 0 of what [seek] addresses. *)
type input = Input.t = {
  read : bytes -> int -> int -> int;
  seekable : seekable option;
}

(** From 1 to 8 channels, of 8, 12, 16, 20, 24 or 32 bits, and [compression]
    from 0 to 8. *)
type config = Codec.config = {
  channels : int;
  sample_rate : int;
  bits_per_sample : int;
  compression : int;
}

(** Written as the front cover. *)
type picture = Codec.picture = { mime_type : string; data : string }

(** 16 bits, and a compression of 5. *)
val default : channels:int -> sample_rate:int -> config

(** The comments {!Encoder.create} accepts as one list, and the keys of the
    others. *)
val writable_comments :
  (string * string) list -> (string * string) list * string list

(** Whether {!Encoder.create} accepts a picture. *)
val writable_picture : picture -> bool

module Encoder = Encoder
module Decoder = Decoder

(** For FLAC in other containers. *)
module Internal : sig
  module Codec = Codec
  module Frame = Frame
  module Metadata = Metadata
end
