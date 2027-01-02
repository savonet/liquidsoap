open Support

let links =
  [
    (Subject.vorbis, 44100, 60000, 11);
    (Subject.opus, 48000, 50000, 12);
    (Subject.flac_ogg, 96000, 90000, 13);
    (Subject.vorbis, 48000, 1, 14);
    (Subject.opus, 48000, 300, 15);
    (Subject.flac_ogg, 44100, 50000, 16);
  ]

let rate_of (codec : Subject.codec) rate =
  if codec.name = "opus" then 48000 else rate

let data ~beside =
  String.concat ""
    (List.map
       (fun (codec, rate, length, seed) ->
         let link =
           Subject.encode ~page_size:2000 codec ~rate
             (Signal.noise ~seed 2 length)
         in
         if beside then
           Mux.beside
             ~before:[Mux.other_stream ~serial:(1000 + seed) ~size:3000 30]
             ~after:[Mux.other_stream ~serial:(2000 + seed) 10]
             link
         else link)
       links)

let () =
  List.iter
    (fun beside ->
      let name = if beside then "with other streams" else "alone" in
      let data = data ~beside in
      let whole = Subject.decode Subject.vorbis data in
      let reader = Subject.vorbis.open_reader data in
      let starts =
        List.rev
          (snd
             (List.fold_left
                (fun (start, starts) (codec, rate, length, _) ->
                  ( start +. (float length /. float (rate_of codec rate)),
                    start :: starts ))
                (0., []) links))
      in
      let duration = Option.get (reader.duration ()) in
      let check index fraction =
        let codec, rate, length, _ = List.nth links index in
        let rate = float (rate_of codec rate) in
        let sample = Float.to_int (float length *. fraction) in
        let target = List.nth starts index +. (float sample /. rate) in
        let time = reader.seek target in
        Check.that
          (Float.abs (time -. target) < 0.5 /. rate)
          "%s: link %d, %g of it: asked %f, got %f" name index fraction target
          time;
        let { Subject.summary; audio; _ } = Subject.play reader in
        let expected = List.filteri (fun i _ -> i >= 2 * index) whole.summary in
        let expected =
          match expected with
            | link :: `Audio length :: rest ->
                link :: `Audio (length - sample) :: rest
            | _ -> assert false
        in
        let summary =
          match summary with
            | `Audio _ :: _ -> List.hd expected :: summary
            | s -> s
        in
        Subject.check_summary ~expected summary "%s: from link %d" name index;
        List.iteri
          (fun i audio ->
            let whole = List.nth whole.audio (index + i) in
            let count = Signal.length audio in
            let first = Signal.length whole - count in
            Check.that
              (Signal.distance audio (Signal.sub whole first count) <= 0.1)
              "%s: audio of link %d from link %d" name (index + i) index)
          audio;
        Check.that
          (Float.abs (reader.position () -. duration) < 1e-6)
          "%s: position at the end" name
      in
      List.iter
        (fun (index, fraction) -> check index fraction)
        [
          (0, 0.);
          (5, 0.5);
          (0, 0.5);
          (2, 0.9);
          (1, 0.);
          (3, 0.);
          (4, 0.5);
          (2, 0.);
          (5, 0.99);
          (1, 0.99);
          (1, 0.5);
          (0, 0.99);
        ])
    [false; true];
  Check.finish ()
