open Support

let () =
  List.iter
    (fun (codec : Subject.codec) ->
      List.iter
        (fun page_duration ->
          let samples = Signal.noise ~level:1e-6 1 (48000 * 10) in
          let data =
            Subject.encode ~page_size:65025 ~page_duration codec ~rate:48000
              samples
          in
          ignore
            (List.fold_left
               (fun previous (page : Pages.t) ->
                 let position = Int64.to_int page.granulepos in
                 Check.that
                   (float (position - previous) <= 48000. *. page_duration)
                   "%s: a page of %d samples, at most %g s" codec.name
                   (position - previous) page_duration;
                 position)
               0 (Pages.walk data)))
        [1.; 0.1])
    [Subject.vorbis; Subject.opus];
  Check.finish ()
