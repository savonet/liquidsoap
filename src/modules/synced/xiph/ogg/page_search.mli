(** Pages of an input that can seek, found by reading little of it. Searches are
    over the pages that start at [from] or after, and before [before], and that
    [accept] keeps. *)

val first :
  Page_reader.t -> from:int -> before:int -> (Page.t -> bool) -> Page.t option

val last :
  Page_reader.t -> from:int -> before:int -> (Page.t -> bool) -> Page.t option

(** The last one comes first. *)
val last_two :
  Page_reader.t -> from:int -> before:int -> (Page.t -> bool) -> Page.t list

(** [last_below pages ~from ~before accept below] is the last page for which
    [below] is true, when it is true up to some place and false after. *)
val last_below :
  Page_reader.t ->
  from:int ->
  before:int ->
  (Page.t -> bool) ->
  (Page.t -> bool) ->
  Page.t option

(** The first page for which [inside] is false, when it is true before. *)
val first_outside :
  Page_reader.t -> from:int -> before:int -> (Page.t -> bool) -> Page.t option
