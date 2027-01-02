(** A physical stream read from a place to the end, link after link.

    {!next} gives the events in order, each with its time. An exception of the
    input passes through it, and the same call then goes on. *)

type event =
  | Link of Player.t
  | Refused of Opening.refusal
  | Player of Player.event

type stage = Opening of Opening.t | Playing of Player.t | Over

(** [base] is the time at which the current link starts, and [events] those
    ready, in order. *)
type t = private {
  guard : Contract.guard;
  decoders : Decoder.t list;
  pages : Page_reader.t;
  mutable stage : stage;
  mutable torn : bool;
  mutable base : float;
  mutable events : (event * float) list;
}

(** [limit] is {!Page_reader.create}'s. Errors of codecs make the object of that
    guard failed. *)
val create : ?limit:int -> Contract.guard -> Input.source -> Decoder.t list -> t

val next : t -> (event * float) option

(** Puts an event back before the others. *)
val push_back : t -> event * float -> unit

(** Starts again at the link whose first page is there. *)
val goto : t -> int -> base:float -> unit

(** Ends there. *)
val stop : t -> base:float -> unit

(** Goes to another page of the link being played, and drops the events ready.
*)
val move : t -> Player.t -> int -> base:float -> unit

(** Time of the next sample, leaving out the events ready. *)
val position : t -> float
