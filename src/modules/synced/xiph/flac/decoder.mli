(** A native FLAC stream to audio. *)

type t

(** [vendor] is empty when the stream has no comments. *)
type info = {
  channels : int;
  sample_rate : int;
  bits_per_sample : int;
  total_samples : int64 option;
  vendor : string;
  comments : (string * string) list;
}

(** A [Gap] is where audio was lost, with how many samples when it is known. *)
type event = Audio of float array array | Gap of int option | End

exception Not_flac

(** Reads up to the first frame. Raises [Not_flac]. *)
val create : Input.t -> t

val info : t -> info

(** An exception of the input passes, and the next call goes on. *)
val read : t -> event

(** Time of the next sample, in seconds from the first one of the stream. *)
val position : t -> float

(** As the stream says, and [None] when it does not or was seen to be wrong. *)
val duration : t -> float option

val can_seek : t -> bool

(** Goes to a time, exact to the sample, and returns the one reached. After an
    exception of the input in there, only [seek] and {!close} are allowed until
    a seek succeeds. Raises [Not_seekable]. *)
val seek : t -> float -> float

val close : t -> unit
