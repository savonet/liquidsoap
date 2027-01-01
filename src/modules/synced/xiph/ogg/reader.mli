(** An Ogg stream to audio. One logical stream of each link is played, by the
    first of the decoders given that recognizes it.

    {!create} reads up to the end of the first link's headers. {!read} then
    gives the events in order, [Link] before the audio of each link. *)

type t

(** [others] names the streams of the link that are not played: a decoder's
    name, ["theora"], ["skeleton"] or ["unknown"]. *)
type link = {
  codec : string;
  channels : int;
  sample_rate : int;
  vendor : string;
  comments : (string * string) list;
  others : string list;
}

(** A [Gap] is where audio was lost, with how many samples when it is known.
    [Skipped] is a link that cannot be played, and why. *)
type event =
  | Link of link
  | Audio of float array array
  | Gap of int option
  | Skipped of string
  | End

exception Not_ogg
exception Unsupported of string

(** Raises [Not_ogg] or [Unsupported]. *)
val create : decoders:Decoder.t list -> Input.t -> t

(** The last link reported by {!read}, or the first. *)
val link : t -> link

(** An exception of the input passes, and the next call goes on. *)
val read : t -> event

(** Time of the next sample, in seconds from the start of the stream. *)
val position : t -> float

(** [None] when the input cannot seek. Changes nothing to what {!read} gives. *)
val duration : t -> float option

val can_seek : t -> bool

(** Goes to a time, exact to the sample, and returns the one reached. After an
    exception of the input in there, only [seek] and {!close} are allowed until
    a seek succeeds. Raises [Not_seekable]. *)
val seek : t -> float -> float

val close : t -> unit
