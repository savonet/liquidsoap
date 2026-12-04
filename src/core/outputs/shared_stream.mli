(** The records of one writer's stream for readers that start in its middle
    (shared-stream.md): the candidates where a reader can start, each with the
    bytes it is sent first (empty at a stream start, whose bytes begin with
    their header), and the choice of a reader's start.

    A user takes a {!chunk} from each output of its encoder, appends it with
    {!append} at the offset where its bytes land, and starts each reader with
    {!choose} or, with no history, {!first_from}. A new writer starts again from
    {!empty}. Values are immutable: harbor publishes them to concurrent readers.
*)

type candidate = { offset : int; header : Strings.t }
type t

(** What an encoder's output tells about where readers can start in it. *)
type chunk

(** A writer that has written nothing yet. *)
val empty : t

(** Reads the encoder's stream start, header and access points for the bytes it
    just returned. The header is shared, not copied. *)
val chunk : Encoder.encoder -> Strings.t -> chunk

(** Records a chunk whose bytes land at [tail]. Access points before the
    writer's first stream start are not candidates: their header is unknown. *)
val append : t -> tail:int -> chunk -> t

(** Drops the candidates before [window]. *)
val prune : t -> window:int -> t

(** The offset of the newest candidate. *)
val newest : t -> int option

(** The first candidate at or after an offset: the start of a reader with no
    history that arrived when the tail was there. *)
val first_from : t -> int -> candidate option

(** The start of a reader asking for [history] bytes, among the candidates at or
    after [window]: the newest one that gives at least [history] bytes, else the
    oldest; [None] when there is no candidate. *)
val choose : t -> tail:int -> window:int -> history:int -> candidate option
