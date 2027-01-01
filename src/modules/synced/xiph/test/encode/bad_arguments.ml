open Support

let () =
  List.iter
    (fun (codec : Subject.codec) ->
      let writer = codec.create ~channels:2 ~rate:48000 () in
      let samples = Signal.tone 2 5000 in
      List.iter
        (fun (name, samples, offset, length) ->
          Check.raises Check.invalid_argument
            (fun () -> writer.encode samples offset length)
            "%s: %s" codec.name name)
        [
          ("no channel", [||], 0, 0);
          ("one channel", [| samples.(0) |], 0, 10);
          ("three channels", Signal.tone 3 100, 0, 10);
          ("uneven", [| samples.(0); [| 0. |] |], 0, 1);
          ("negative offset", samples, -1, 10);
          ("negative length", samples, 0, -1);
          ("too long", samples, 0, 5001);
          ("offset too far", samples, 4991, 10);
          ("overflow", samples, max_int, 10);
          ("length overflow", samples, 10, max_int);
        ];
      let first = writer.encode samples 0 5000 in
      let data = first ^ writer.finish () in
      let audio = Subject.only_audio codec (Subject.decode codec data) in
      Check.equal_int ~expected:5000 (Signal.length audio) "%s: still usable"
        codec.name)
    Subject.all;
  Check.finish ()
