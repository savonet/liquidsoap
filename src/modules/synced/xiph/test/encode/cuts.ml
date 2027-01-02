open Support

let cuts =
  [
    ("of 1", fun _ -> 1);
    ("of 0 and 977", fun call -> if call land 1 = 0 then 0 else 977);
    ("growing", fun call -> call);
    ("of 30000", fun _ -> 30000);
  ]

let () =
  List.iter
    (fun (codec : Subject.codec) ->
      let samples = Signal.noise 2 20000 in
      let decode data = Subject.only_audio codec (Subject.decode codec data) in
      let whole = decode (Subject.encode codec ~rate:48000 samples) in
      List.iter
        (fun (name, cut) ->
          let audio = decode (Subject.encode ~cut codec ~rate:48000 samples) in
          Check.that (audio = whole) "%s, pieces %s: same audio" codec.name name)
        cuts)
    Subject.all;
  Check.finish ()
