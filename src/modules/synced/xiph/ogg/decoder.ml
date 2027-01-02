(** What a codec supplies to read its streams. It knows packets, and nothing of
    pages, links, positions or seeking. *)

(** [pre_skip] is how many samples to drop at the start of a link, and
    [pre_roll] how many to decode before the sample of a seek. [drop_early] is
    whether a first page whose position is lower than its duration starts with
    samples to drop. *)
type format = {
  channels : int;
  sample_rate : int;
  vendor : string;
  comments : (string * string) list;
  pre_skip : int;
  pre_roll : int;
  drop_early : bool;
}

(** [header] is given the first packets until it is ready. [`Ready_before] says
    that this packet is audio already.

    [duration] is how many samples a packet gives after the previous one,
    without decoding, or [None] when it is malformed. [decode] returns as many,
    or [None] when it refuses the packet. [restart] forgets past packets, and
    keeps the headers. *)
type instance = {
  header :
    string ->
    [ `More | `Ready of format | `Ready_before of format | `Refused of string ];
  duration : previous:string option -> string -> int option;
  decode : string -> float array array option;
  restart : unit -> unit;
  close : unit -> unit;
}

(** [recognize] is given the first packet of a stream, and never raises. *)
type t = {
  name : string;
  recognize : string -> bool;
  create : unit -> instance;
}
