(** Where the links of an input that can seek are, and how long each is. *)

(** [audio] is as in {!Player.t}. [origin] is the granule position of the first
    sample given, and [length] how many there are. *)
type playable = {
  format : Decoder.format;
  serial : int;
  audio : int option;
  origin : int;
  length : int;
}

(** A link takes the bytes from [start] to [stop], and begins at the time
    [base]. *)
type link = {
  start : int;
  stop : int;
  base : float;
  playable : playable option;
}

type t = { links : link list; duration : float }

val build : Contract.guard -> Input.source -> Decoder.t list -> t

(** The link and the sample of a time, or [None] from the end on. *)
val locate : t -> float -> (link * playable * int) option

(** [entry_page pages link playable granule] is where to start decoding so as to
    be right from that granule position on, or [None] when it is from the link's
    first audio. *)
val entry_page : Page_reader.t -> link -> playable -> int -> int option
