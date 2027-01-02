open Support

let () =
  List.iter
    (fun ((codec : Subject.codec), data, seconds) ->
      let size = String.length data in
      let reader = codec.open_reader data in
      let read = reader.counters in
      let cost name f =
        let before = read.bytes_read in
        let result = f () in
        let bytes = read.bytes_read - before in
        Check.that
          (bytes < 1_500_000 && bytes < size / 5)
          "%s: %s read %d bytes of %d" codec.name name bytes size;
        result
      in
      let duration = cost "duration" reader.duration in
      if codec.name <> "native" then
        Check.that
          (Float.abs (Option.get duration -. seconds) < 1e-6)
          "%s: duration" codec.name;
      List.iter
        (fun fraction ->
          let time = fraction *. seconds in
          let reached =
            cost (Printf.sprintf "seek to %g" time) (fun () -> reader.seek time)
          in
          Check.that (Float.abs (reached -. time) < 1e-4) "%s: seek" codec.name)
        [0.5; 0.01; 0.999; 0.3])
    (let part = Signal.noise 2 (48000 * 60) in
     let flac = Subject.encode Subject.flac_ogg ~rate:48000 part in
     let native = Subject.encode Subject.native ~rate:48000 part in
     [
       (Subject.flac_ogg, flac, 60.);
       (Subject.native, native, 60.);
       ( Subject.flac_ogg,
         flac ^ Mux.chained ~rate:48000 Subject.flac_ogg [part],
         120. );
     ]);
  Check.finish ()
