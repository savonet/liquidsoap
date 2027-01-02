(** Plays one logical stream of a link, once its headers are read.

    {!add_page} is given each page of the stream, when {!has_packets} is false.
    {!step} then decodes one packet, and {!finish} is called when the link is
    over. Nothing here reads the input. *)

(** Where the link starts in the input, and its serial numbers. *)
type place = { start : int; serials : int list }

(** An audio is never empty. *)
type event = Gap of int option | Audio of float array array

(** [audio] is where the pages after the headers start, unless the last page of
    the headers holds audio too. *)
type t = private {
  place : place;
  serial : int;
  codec : string;
  others : string list;
  audio : int option;
  format : Decoder.format;
  instance : Decoder.instance;
  mutable packets : Depacketizer.t;
  mutable timeline : Timeline.t;
  mutable from : int;
  mutable pending : string list;
  mutable granule : int option;
  mutable eos : bool;
  mutable previous : string option;
  mutable damage : int option;
  mutable heard : bool;
}

val create :
  place:place ->
  serial:int ->
  codec:string ->
  others:string list ->
  packets:Depacketizer.t ->
  audio:int option ->
  instance:Decoder.instance ->
  Decoder.format ->
  t

(** Gives the packets of a page already taken apart. *)
val load : t -> string list -> granule:int option -> eos:bool -> unit

val add_page : t -> Page.t -> unit
val has_packets : t -> bool

(** Whether the last page was played. *)
val ended : t -> bool

(** Events, each with its position in samples. *)
val step : t -> (event * int) list

(** Counts the packets of the page without decoding them. *)
val skim : t -> unit

(** [torn] is whether bytes were lost after the last page. *)
val finish : t -> torn:bool -> (event * int) option

(** Position in samples of what comes next. *)
val position : t -> int

(** Starts again from the first audio page. *)
val rewind : t -> unit

(** Starts again from a page in the middle. *)
val join : t -> origin:int -> unit

(** Drops what comes before that granule position. *)
val drop_before : t -> int -> unit

val close : t -> unit
