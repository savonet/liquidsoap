(** One logical stream's packets to pages. A codec calls {!add_headers} once,
    then {!add} for each audio packet, and {!take} after either. *)

type parameters = private { page_size : int; page_duration : float }

(** [page_size] is in bytes, 1 to 65025, 4096 by default. [page_duration] is in
    seconds, 1 by default. Raises [Invalid_configuration]. *)
val parameters : ?page_size:int -> ?page_duration:float -> unit -> parameters

type t

(** [granule_rate] is how many granule positions make a second. *)
val create : serial:int -> granule_rate:int -> parameters -> t

(** The first is alone on its page, and audio starts on a page of its own. *)
val add_headers : t -> string list -> unit

val add : t -> Page.packet -> unit

(** The pages closed since the last call. *)
val take : t -> string
