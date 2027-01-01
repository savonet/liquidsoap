(** Samples of any cut to chunks of one size, so that how a caller splits its
    input cannot change what a codec is given. *)

type t

val create : channels:int -> int -> t

(** [add t samples offset length f] calls [f] with each chunk that gets full.
    The arrays are reused once [f] has returned. *)
val add :
  t -> float array array -> int -> int -> (float array array -> unit) -> unit

(** The chunk being filled, and how many samples of it are. *)
val data : t -> float array array

val filled : t -> int

(** Completes the chunk being filled with silence, and starts another: {!data}
    holds the one completed until the next {!add}. *)
val pad : t -> unit
