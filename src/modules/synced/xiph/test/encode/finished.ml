open Support

let () =
  List.iter
    (fun (codec : Subject.codec) ->
      let samples = Signal.noise 1 5000 in
      let writer = codec.create ~channels:1 ~rate:48000 () in
      ignore (writer.encode samples 0 5000);
      Check.that (writer.finish () <> "") "%s: finish" codec.name;
      Check.that (writer.finish () = "") "%s: finish again" codec.name;
      Check.raises Check.invalid_argument
        (fun () -> writer.encode samples 0 5000)
        "%s: encode once finished" codec.name)
    Subject.all;
  let encoder =
    Flac.Encoder.create (Flac.default ~channels:1 ~sample_rate:48000)
  in
  ignore (Flac.Encoder.encode encoder (Signal.noise 1 5000) 0 5000);
  Check.that
    ((Flac.Encoder.finish encoder).rewrite <> None)
    "native: finish gives a rewrite";
  Check.that
    (Flac.Encoder.finish encoder = { data = ""; rewrite = None })
    "native: no rewrite the second time";
  Check.finish ()
