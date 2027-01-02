open Support

let () =
  List.iter
    (fun (codec : Subject.codec) ->
      List.iter
        (fun position ->
          let samples = Signal.impulse 1 20000 position in
          let data = Subject.encode codec ~rate:48000 samples in
          let audio = Subject.only_audio codec (Subject.decode codec data) in
          let peak = Signal.peak audio.(0) in
          let allowed = if codec.lossless then 0 else 5 in
          Check.that
            (abs (peak - position) <= allowed)
            "%s: the impulse of %d is at %d" codec.name position peak)
        [500; 7777; 19000])
    Subject.all;
  Check.finish ()
