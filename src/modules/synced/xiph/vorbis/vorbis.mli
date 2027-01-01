(** Vorbis in Ogg. *)

(** [Quality] is from -0.1 to 1. Rates are in bits per second, at least one is
    given, and three equal ones make a constant rate. *)
type bitrate =
  | Quality of float
  | Managed of {
      nominal : int option;
      minimum : int option;
      maximum : int option;
    }

(** From 1 to 8 channels. *)
type config = { channels : int; sample_rate : int; bitrate : bitrate }

(** A page closes when it holds [page_size] bytes, from 1 to 65025 and 4096 by
    default, or before it lasts more than [page_duration] seconds, 1 by default.
    Raises [Ogg.Invalid_configuration]. *)
val encoder :
  ?page_size:int -> ?page_duration:float -> config -> Ogg.Writer.encoder

val decoder : Ogg.Codec.Decoder.t
