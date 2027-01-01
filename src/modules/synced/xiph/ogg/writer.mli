(** Samples to a chained Ogg stream of one logical stream per link.

    {!start_link} gives the comments of the next link, which the next samples
    open. The data of all outputs, in order, is the stream. *)

type t

(** Comes from a codec package, with its configuration. *)
type encoder = {
  channels : int;
  start : serial:int -> Pager.parameters -> Comments.t -> string * running;
}

(** What a codec supplies for each link. {!encoder.start} returns the header
    pages. Every string is whole pages, and [finish] also gives bytes to put in
    place of as many, at a position in the link. [encode] always comes with
    samples, and [finish] after an [encode]. *)
and running = {
  encode : float array array -> int -> int -> string;
  finish : unit -> string * (int * string) option;
  close : unit -> unit;
}

(** [link_start] is the offset in [data] of a new link. [rewrite] is bytes to
    put in place of as many, at a position in all of the writer's output: a
    caller whose destination can seek should do it. *)
type output = {
  data : string;
  link_start : int option;
  rewrite : (int64 * string) option;
}

(** [page_size] is in bytes, 1 to 65025, 4096 by default. [page_duration] is in
    seconds, 1 by default. Raises [Invalid_configuration]. *)
val create : ?page_size:int -> ?page_duration:float -> encoder -> t

(** Raises [Invalid_comment], with nothing changed. *)
val start_link : t -> (string * string) list -> unit

(** [encode t samples offset length], one array per channel. *)
val encode : t -> float array array -> int -> int -> output

(** Ends the link and the stream. Returns nothing the second time. *)
val finish : t -> output

(** The header pages of the open link, for a reader that comes late. *)
val header : t -> string

val close : t -> unit
