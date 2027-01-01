open Support

let () =
  let wild =
    [| nan; infinity; neg_infinity; 1e300; -1e300; 5.; -5.; 1e-320 |]
  in
  List.iter
    (fun (codec : Subject.codec) ->
      let samples =
        Signal.make 2 20000 (fun _ index -> wild.(index mod Array.length wild))
      in
      let data = Subject.encode codec ~rate:48000 samples in
      let audio = Subject.only_audio codec (Subject.decode codec data) in
      let as_zero =
        Array.map (Array.map (fun x -> if Float.is_nan x then 0. else x))
      in
      let data = Subject.encode codec ~rate:48000 (as_zero samples) in
      Check.that
        (Subject.only_audio codec (Subject.decode codec data) = audio)
        "%s: nan is silence" codec.name;
      let limit = if codec.lossless then 1. else 3. in
      Check.that
        (Array.for_all (Array.for_all (fun x -> Float.abs x <= limit)) audio)
        "%s: wild values stay in range" codec.name;
      if codec.lossless then
        for index = 0 to 7 do
          let expected =
            [|
              0.;
              1. -. (1. /. 32768.);
              -1.;
              1. -. (1. /. 32768.);
              -1.;
              1. -. (1. /. 32768.);
              -1.;
              0.;
            |].(index)
          in
          Check.that
            (audio.(0).(index) = expected)
            "%s: %g gives %g" codec.name wild.(index)
            audio.(0).(index)
        done;
      (* A constant over 1 is as loud as 1, and not wrapped around. *)
      let loud = Signal.tone ~level:3. 1 20000 in
      let data = Subject.encode codec ~rate:48000 loud in
      let audio = Subject.only_audio codec (Subject.decode codec data) in
      let clipped =
        Array.map (Array.map (fun x -> Float.min 1. (Float.max (-1.) x))) loud
      in
      let error = Signal.level (Array.map2 ( -. ) audio.(0) clipped.(0)) in
      Check.that (error < 0.1) "%s: clipping, an error of %g" codec.name error)
    Subject.all;
  Check.finish ()
