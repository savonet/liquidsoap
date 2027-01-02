open Support

let () =
  List.iter
    (fun (codec : Subject.codec) ->
      let writer =
        codec.create ~comments:[("TITLE", "nothing")] ~channels:2 ~rate:48000 ()
      in
      let empty = Signal.silence 2 0 and some = Signal.silence 2 10 in
      Check.that (writer.encode empty 0 0 = "") "%s: empty arrays" codec.name;
      Check.that (writer.encode some 5 0 = "") "%s: a length of 0" codec.name;
      Check.that (writer.finish () = "") "%s: finish" codec.name;
      Check.that (writer.finish () = "") "%s: finish again" codec.name;
      Check.raises Check.invalid_argument
        (fun () -> writer.encode some 0 10)
        "%s: encoding once finished" codec.name)
    Subject.all;
  let encoder =
    Flac.Encoder.create (Flac.default ~channels:1 ~sample_rate:48000)
  in
  Check.that
    (Flac.Encoder.finish encoder = { data = ""; rewrite = None })
    "native: nothing to rewrite";
  List.iter
    (fun encoder ->
      let writer = Ogg.Writer.create encoder in
      Check.that (Ogg.Writer.header writer = "") "no header before samples";
      Ogg.Writer.start_link writer [("TITLE", "a")];
      Ogg.Writer.start_link writer [("TITLE", "b")];
      let { Ogg.Writer.data; link_start; rewrite } = Ogg.Writer.finish writer in
      Check.that
        (data = "" && link_start = None && rewrite = None)
        "links without samples give nothing")
    [
      Subject.vorbis_encoder ~channels:1 ~rate:44100;
      Subject.opus_encoder ~channels:1 ~rate:48000;
      Subject.flac_encoder ~channels:1 ~rate:44100;
    ];
  Check.finish ()
