(** Pages of one logical stream to packets. *)

type t

(** Packets above this size, in bytes, are dropped as damage. *)
val max_packet_size : int

(** Starts anywhere: the first page sets what page number comes next. *)
val create : unit -> t

(** The packets that end on a page, and whether some were lost before or on it.
*)
val add : t -> Page.t -> string list * bool
