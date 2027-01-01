open Support

let () =
  List.iter
    (fun (codec : Subject.codec) ->
      List.iter
        (fun length ->
          let samples = Signal.tone 2 length in
          let data = Subject.encode codec ~rate:48000 samples in
          let audio = Subject.only_audio codec (Subject.decode codec data) in
          Check.equal_int ~expected:length (Signal.length audio)
            "%s, %d samples" codec.name length;
          Check.equal_int ~expected:length
            (Reference.length ~codec:codec.name ~channels:2 data)
            "%s, %d samples, elsewhere" codec.name length)
        [1; 100; codec.frame - 1; codec.frame; codec.frame + 1; 100000])
    Subject.all;
  Check.finish ()
