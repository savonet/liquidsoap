(** Media time of a raw MPEG audio (Layer III) or ADTS stream, read from the
    headers of its frames. [Hls_packed] feeds it the encoder's output and stamps
    each segment with the time of the frames written before it. *)

type t

val create : unit -> t

(** Read the frames of the next bytes of the stream. Bytes outside a frame are
    skipped until the next frame header. *)
val add : t -> Strings.t -> unit

(** The duration, in main ticks, of the frames whose header has been read. *)
val time : t -> int
