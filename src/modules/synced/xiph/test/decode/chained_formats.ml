open Support

let () =
  let links =
    [
      (Subject.vorbis, 2, 44100, 30000);
      (Subject.opus, 1, 24000, 10000);
      (Subject.flac_ogg, 6, 96000, 20000);
      (Subject.vorbis, 1, 22050, 5000);
      (Subject.flac_ogg, 2, 44100, 1);
      (Subject.opus, 2, 48000, 7000);
    ]
  in
  let data, expected, alone =
    List.fold_left
      (fun (data, expected, alone)
           ((codec : Subject.codec), channels, rate, length) ->
        let link =
          Subject.encode codec ~rate (Signal.tone ~rate channels length)
        in
        let output_rate = if codec.name = "opus" then 48000 else rate in
        ( data ^ link,
          expected
          @ [
              `Link (codec.name, channels, output_rate);
              `Audio (length * output_rate / rate);
            ],
          alone @ (Subject.decode codec link).audio ))
      ("", [], []) links
  in
  List.iter
    (fun seekable ->
      let played = Subject.decode ~seekable Subject.vorbis data in
      Subject.check_summary ~expected played.summary "the chain";
      Check.that (played.audio = alone) "each link as when alone")
    [true; false];
  Check.finish ()
