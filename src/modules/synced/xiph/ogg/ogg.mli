(** Chained Ogg streams of audio, both ways.

    {!Writer} takes samples and returns bytes, {!Reader} the opposite. The
    codecs come from other packages: [Vorbis], [Opus] and [Flac_ogg]. *)

(** A configuration out of range, or refused by the codec's library. *)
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

(** The comments {!Writer.start_link} accepts as one list, and the keys of the
    others. *)
val writable_comments :
  (string * string) list -> (string * string) list * string list

module Writer = Writer
module Reader = Reader

(** For codec packages. *)
module Codec : sig
  module Chunks = Chunks
  module Comments = Comments
  module Contract = Contract
  module Decoder = Decoder
  module Page = Page
  module Pager = Pager
end
