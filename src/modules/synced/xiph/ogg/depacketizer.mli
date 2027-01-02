(** Pages of one logical stream to packets. *)

type t

(** Starts anywhere: the first page sets what page number comes next. *)
val create : unit -> t

(** The packets that end on a page, and whether some were lost before or on it.
    A packet over 32 MiB is dropped as damage. *)
val add : t -> Page.t -> string list * bool
