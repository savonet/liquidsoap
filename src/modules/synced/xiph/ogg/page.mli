(** Ogg pages and packets as plain values. *)

type packet = { data : string; granulepos : int64; bos : bool; eos : bool }

(** A page read at [offset] of the input. [segments] holds one size per byte. *)
type t = {
  offset : int;
  continued : bool;
  bos : bool;
  eos : bool;
  granulepos : int64;
  serial : int;
  number : int;
  segments : string;
  body : string;
}

(** Largest size of a page. *)
val max_size : int

(** Size of a page's header before its segments. *)
val fixed_header : int

val capture : string

val build :
  continued:bool ->
  bos:bool ->
  eos:bool ->
  granulepos:int64 ->
  serial:int ->
  number:int ->
  segments:string ->
  string ->
  string

(** Expects exactly one page, whose checksum was verified. *)
val parse : offset:int -> string -> t

val has_valid_checksum : string -> bool

(** Sum of segment sizes. *)
val body_length : string -> int

val ends_packet : t -> bool

(** The granule position, when it says something. *)
val known_granule : t -> int option

val size : t -> int

(** Size of the page that starts at this offset of a string. *)
val size_at : string -> int -> int

(** Length of the whole pages a string starts with. *)
val whole_pages : string -> int
