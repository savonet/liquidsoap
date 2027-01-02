open Support

(* A seek that is refused changes nothing: reading goes on. *)
let () =
  List.iter
    (fun (codec : Subject.codec) ->
      let data = Subject.encode codec ~rate:48000 (Signal.noise 1 20000) in
      List.iter
        (fun (name, seekable, time, expected) ->
          let reader = codec.open_reader ~seekable data in
          ignore (reader.read ());
          ignore (reader.read ());
          let position = reader.position () in
          Check.raises expected
            (fun () -> reader.seek time)
            "%s: %s" codec.name name;
          Check.that
            (reader.position () = position)
            "%s: %s, the position is kept" codec.name name;
          Check.that
            (match reader.read () with
              | Audio _ | End -> true
              | Link _ | Gap _ | Skipped _ -> false)
            "%s: %s, reading goes on" codec.name name)
        [
          ("seek to nan", true, nan, Check.invalid_argument);
          ("not seekable", false, 0., Check.not_seekable);
        ])
    Subject.all;
  Check.finish ()
