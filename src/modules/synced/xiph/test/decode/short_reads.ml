open Support

let () =
  let rates = [48000; 24000] in
  let in_ogg =
    String.concat ""
      (List.concat_map
         (fun codec ->
           List.map
             (fun rate -> Subject.encode codec ~rate (Signal.noise 2 12000))
             rates)
         Subject.in_ogg)
  in
  let native =
    Subject.encode Subject.native ~rate:48000 (Signal.noise 2 12000)
  in
  List.iter
    (fun ((codec : Subject.codec), data) ->
      let whole = Subject.decode codec data in
      List.iter
        (fun chunk ->
          let played = Subject.decode ~chunk ~seekable:false codec data in
          Subject.check_summary ~expected:whole.summary played.summary
            "%s, reads of %d" codec.name chunk;
          Check.that (whole = played) "%s, reads of %d: audio" codec.name chunk)
        [1; 7; 1000])
    [(Subject.vorbis, in_ogg); (Subject.native, native)];
  Check.finish ()
