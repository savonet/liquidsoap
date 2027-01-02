(** FLAC in Ogg. *)

(** libFLAC decides where its pages close. Raises [Ogg.Invalid_configuration].
*)
val encoder : ?picture:Flac.picture -> Flac.config -> Ogg.Writer.encoder

val decoder : Ogg.Codec.Decoder.t
