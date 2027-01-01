(** Samples to a native FLAC stream. The data of all outputs, in order, is the
    stream. *)

type t

(** [rewrite] comes with the end: bytes to put in place of as many, at a
    position in all of the output. A caller whose destination can seek should do
    it, as it gives the stream's length. *)
type output = { data : string; rewrite : (int * string) option }

(** Raises [Invalid_configuration] or [Invalid_comment]. *)
val create :
  ?comments:(string * string) list ->
  ?picture:Codec.picture ->
  Codec.config ->
  t

(** [encode t samples offset length], one array per channel. *)
val encode : t -> float array array -> int -> int -> output

(** Returns nothing the second time. *)
val finish : t -> output

(** What the stream starts with, for a reader that comes late. *)
val header : t -> string

val close : t -> unit
