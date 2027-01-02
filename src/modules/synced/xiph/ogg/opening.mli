(** From the pages where a link begins to a player for it. *)

(** [Searching] is for the first page of a link, [Starting] holds those read so
    far, the last one first, and [Headers] is the stream chosen. *)
type candidate

type headers
type t = Searching | Starting of candidate list | Headers of headers
type refusal = { reason : string; only_skeleton : bool; place : Player.place }

(** [`Again] says that the page belongs to the next link, and has to be given
    again. *)
type outcome =
  | Continue of t
  | Opened of Player.t
  | Refused of refusal * [ `Consumed | `Again ]

val feed : Decoder.t list -> t -> Page.t -> outcome

(** At the end of the input. *)
val finish : Decoder.t list -> t -> refusal option

val close : t -> unit
