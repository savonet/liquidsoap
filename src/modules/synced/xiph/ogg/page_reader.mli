(** Bytes to pages. Bytes that are not a page are dropped, and the search goes
    on in those already held before more are read. *)

type t

(** [limit] is how many bytes the first page has to start in. *)
val create : ?limit:int -> Input.source -> t

val goto : t -> int -> unit

(** Place in the input of what comes next. *)
val offset : t -> int

exception Limit

(** The next page, and whether bytes were dropped before it. [None] at the end
    of the input. Raises [Limit]. *)
val next : t -> (Page.t * bool) option

(** Whether a page was found. *)
val started : t -> bool

(** Whether bytes were dropped since the last page. *)
val torn : t -> bool
