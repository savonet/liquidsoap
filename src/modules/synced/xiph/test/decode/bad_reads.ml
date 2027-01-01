open Support

let () =
  List.iter
    (fun (codec : Subject.codec) ->
      let data = Subject.encode codec ~rate:48000 (Signal.noise 1 50000) in
      List.iter
        (fun (name, result) ->
          List.iter
            (fun bad_call ->
              let calls = ref 0 in
              let position = ref 0 in
              let read buffer offset length =
                incr calls;
                if !calls = bad_call then result length
                else (
                  let count =
                    min (min length 500) (String.length data - !position)
                  in
                  Bytes.blit_string data !position buffer offset count;
                  position := !position + count;
                  count)
              in
              let play () =
                if codec.name = "native" then (
                  let decoder = Flac.Decoder.create { read; seekable = None } in
                  while Flac.Decoder.read decoder <> End do
                    ()
                  done)
                else (
                  let reader =
                    Ogg.Reader.create ~decoders:Subject.decoders
                      { read; seekable = None }
                  in
                  while Ogg.Reader.read reader <> End do
                    ()
                  done)
              in
              Check.raises Check.invalid_argument play "%s: %s at call %d"
                codec.name name bad_call)
            [1; 3; 10])
        [
          ("-1", fun _ -> -1);
          ("one too many", fun length -> length + 1);
          ("min_int", fun _ -> min_int);
        ])
    Subject.all;
  Check.finish ()
