open Support

let () =
  let chained =
    String.concat ""
      (List.map
         (fun codec -> Subject.encode codec ~rate:48000 (Signal.noise 2 40000))
         Subject.in_ogg)
  in
  let files =
    ("chained", Subject.vorbis, chained, 120000)
    :: List.concat_map
         (fun (codec : Subject.codec) ->
           List.map
             (fun length ->
               ( Printf.sprintf "%s of %d" codec.name length,
                 codec,
                 Subject.encode codec ~rate:48000 (Signal.noise 2 length),
                 length ))
             [1; 500; 5000; 100000])
         Subject.in_ogg
  in
  List.iter
    (fun (name, (codec : Subject.codec), data, length) ->
      let whole = Subject.decode codec data in
      let events = ref 0 in
      let reader = codec.open_reader data in
      let asking =
        {
          reader with
          read =
            (fun () ->
              incr events;
              if !events mod 3 = 1 then (
                let position = reader.position () in
                let duration = Option.get (reader.duration ()) in
                Check.equal_int ~expected:length
                  (Float.to_int (Float.round (duration *. 48000.)))
                  "%s: duration" name;
                Check.that
                  (position = reader.position ())
                  "%s: position after asking" name);
              reader.read ());
        }
      in
      Check.that (Subject.play asking = whole) "%s: same events" name;
      let stream = codec.open_reader ~seekable:false data in
      Check.that
        (stream.duration () = None && not (stream.can_seek ()))
        "%s: no duration without seeking" name;
      Check.raises (( = ) Ogg.Not_seekable)
        (fun () -> stream.seek 0.)
        "%s: no seek" name)
    files;
  let config = Flac.default ~channels:1 ~sample_rate:48000 in
  let encoder = Flac.Encoder.create config in
  let data =
    (Flac.Encoder.encode encoder (Signal.noise 1 50000) 0 50000).data
  in
  let last = Flac.Encoder.finish encoder in
  let data = data ^ last.data in
  let position, bytes = Option.get last.rewrite in
  let duration ?seekable data =
    (Subject.native.open_reader ?seekable data).duration ()
  in
  Check.that (duration data = None) "native: unknown";
  let data = Subject.apply_rewrite data position bytes in
  Check.that
    (duration ~seekable:false data = Some (50000. /. 48000.))
    "native: the announced total";
  let cut = String.sub data 0 (String.length data / 2) in
  let reader = Subject.native.open_reader cut in
  let reached = reader.seek 1. in
  Check.that (reached < 0.8 && reader.read () <> End) "native: the first read";
  Check.that (reader.duration () = None) "native: a total seen to be wrong";
  Check.finish ()
