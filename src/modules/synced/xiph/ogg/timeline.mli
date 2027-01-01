(** Which granule position each sample of a link has.

    Pages are announced by {!start_page}, which places {!t.next} at the first
    sample of their packets. The caller then moves [next] by what each packet
    gives, and calls {!end_page}. Damage is announced by {!lose}. *)

(** [`Floating] until a position was seen, and [`Lost] after damage, until the
    next one. *)
type clock = [ `Floating | `Lost | `Sure ]

type t = {
  drop_early : bool;
  mutable clock : clock;
  mutable next : int;
  mutable origin : int;
}

(** [drop_early] is whether a first page whose position is lower than its
    duration starts with samples to drop. *)
val create : pre_skip:int -> drop_early:bool -> t

val lose : t -> unit

(** Starts in the middle of a link whose origin is known, on a page that is not
    the last and has a position. *)
val join : t -> origin:int -> unit

(** [total] is the duration of the page's packets, and [malformed] whether some
    have none. *)
val start_page :
  t -> total:int -> malformed:bool -> eos:bool -> int option -> unit

val end_page : t -> eos:bool -> int option -> unit
