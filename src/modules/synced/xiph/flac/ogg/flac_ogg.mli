(** FLAC in Ogg. *)

(** libFLAC makes the pages, so the writer's page size and duration do not
    apply. Raises [Ogg.Invalid_configuration]. *)
val encoder : ?picture:Flac.picture -> Flac.config -> Ogg.Writer.encoder

val decoder : Ogg.Codec.Decoder.t
