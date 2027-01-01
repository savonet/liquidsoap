open Support

let length = 200000

let () =
  List.iter
    (fun (codec : Subject.codec) ->
      List.iter
        (fun page_size ->
          let name = Printf.sprintf "%s, pages of %d" codec.name page_size in
          let data =
            Subject.encode ~page_size codec ~rate:48000 (Signal.noise 2 length)
          in
          let whole = Subject.only_audio codec (Subject.decode codec data) in
          let edges =
            if codec.name = "native" then [4095; 4096; 4097; 8192]
            else
              List.concat_map
                (fun (page : Pages.t) ->
                  let position = Int64.to_int page.granulepos in
                  [position - 1; position; position + 1])
                (List.filteri (fun i _ -> i mod 17 = 5) (Pages.walk data))
          in
          let reader = codec.open_reader data in
          let used = codec.open_reader data in
          let seek (reader : Subject.reader) sample =
            let target = max 0 (min length sample) in
            let time = reader.seek (float sample /. 48000.) in
            Check.equal_int ~expected:target
              (Float.to_int (Float.round (time *. 48000.)))
              "%s: seek to %d" name sample;
            Check.that (reader.position () = time) "%s: position" name;
            let rec read parts count =
              if count > 20000 then parts
              else (
                match reader.read () with
                  | Subject.Audio samples ->
                      read (samples :: parts) (count + Signal.length samples)
                  | Link _ -> read parts count
                  | End -> parts
                  | Gap _ | Skipped _ ->
                      Check.fail "%s: a gap after a seek to %d" name sample)
            in
            let audio = Signal.concat 2 (List.rev (read [] 0)) in
            let count = Signal.length audio in
            Check.that
              (count > 20000 || target + count = length)
              "%s: audio after %d" name sample;
            let distance =
              Signal.distance audio (Signal.sub whole target count)
            in
            Check.that
              (distance <= codec.tolerance)
              "%s: audio from %d, %g off" name sample distance
          in
          let targets =
            [
              0;
              1;
              1000;
              length - 1;
              length;
              length + 50000;
              0;
              77777;
              150000;
              -5;
            ]
            @ List.filter (( < ) 0) edges
          in
          List.iter (seek reader) targets;
          ignore (used.read ());
          ignore (used.read ());
          List.iter (seek used) (List.rev targets))
        (if codec.name = "native" then [0] else [1; 1000; 65025]))
    Subject.all;
  Check.finish ()
