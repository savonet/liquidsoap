(** Opus in Ogg, with one or two channels. *)

(** [sample_rate] is 8000, 12000, 16000, 24000 or 48000. [`Bits_per_second] goes
    from 500 to 512000, and [complexity] from 0 to 10. [None] leaves the choice
    to libopus. *)
type config = {
  channels : int;
  sample_rate : int;
  application : [ `Voip | `Audio | `Restricted_lowdelay ];
  bitrate : [ `Auto | `Max | `Bits_per_second of int ];
  vbr : [ `None | `Constrained | `Unconstrained ];
  frame_duration : [ `Ms_2_5 | `Ms_5 | `Ms_10 | `Ms_20 | `Ms_40 | `Ms_60 ];
  complexity : int option;
  max_bandwidth : [ `Narrow | `Medium | `Wide | `Super_wide | `Full ] option;
  signal : [ `Voice | `Music ] option;
  dtx : bool;
  phase_inversion : bool;
}

(** [`Audio], [`Auto], [`Constrained], frames of 20 ms, no [dtx], and
    [phase_inversion]. *)
val default : channels:int -> sample_rate:int -> config

(** A page closes when it holds [page_size] bytes, from 1 to 65025 and 4096 by
    default, or before it lasts more than [page_duration] seconds, 1 by default.
    Raises [Ogg.Invalid_configuration]. *)
val encoder :
  ?page_size:int -> ?page_duration:float -> config -> Ogg.Writer.encoder

(** Output is at 48000 Hz, whatever the header says. *)
val decoder : Ogg.Codec.Decoder.t
