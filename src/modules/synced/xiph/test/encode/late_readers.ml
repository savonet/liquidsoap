open Support

let () =
  List.iter
    (fun (codec : Subject.codec) ->
      let samples = Signal.noise 2 20000 in
      let writer = codec.create ~channels:2 ~rate:48000 () in
      let outputs = List.init 10 (fun _ -> writer.encode samples 0 20000) in
      let header = writer.header () in
      let last = writer.finish () in
      let first = List.hd outputs in
      Check.that
        (String.starts_with ~prefix:header first && header <> "")
        "%s: the header is what was written" codec.name;
      let suffix = if codec.name = "native" then ".flac" else ".ogg" in
      List.iteri
        (fun index _ ->
          if index > 0 then (
            let rest = List.filteri (fun i _ -> i >= index) outputs in
            let data = String.concat "" ((header :: rest) @ [last]) in
            let played = Subject.decode codec data in
            let audio = Subject.only_audio codec played in
            Check.that
              (Signal.length audio > (9 - index) * 20000)
              "%s: reading from call %d" codec.name index;
            if index = 5 then
              Check.that
                (Signal.length (Reference.decode ~suffix ~channels:2 data)
                > 80000)
                "%s: reading elsewhere from call %d" codec.name index))
        outputs)
    Subject.all;
  let writer =
    Ogg.Writer.create (Subject.vorbis_encoder ~channels:1 ~rate:48000)
  in
  let samples = Signal.noise 1 50000 in
  for index = 1 to 5 do
    Ogg.Writer.start_link writer [];
    let { Ogg.Writer.data; link_start; _ } =
      Ogg.Writer.encode writer samples 0 50000
    in
    let start = Option.get link_start in
    let link = String.sub data start (String.length data - start) in
    Check.that
      (Pages.bos (List.hd (Pages.walk link)))
      "link %d starts at its first page" index;
    let played = Subject.decode Subject.vorbis link in
    Check.that
      (Signal.length (List.hd played.audio) > 20000)
      "link %d plays from its start" index
  done;
  Check.finish ()
