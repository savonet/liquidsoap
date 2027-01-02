open Support

let encoders =
  [
    ("vorbis", Subject.vorbis_encoder ~channels:2 ~rate:48000);
    ("opus", Subject.opus_encoder ~channels:2 ~rate:48000);
    ("flac", Subject.flac_encoder ~channels:2 ~rate:48000);
  ]

let () =
  List.iter
    (fun (name, encoder) ->
      let writer = Ogg.Writer.create encoder in
      let samples = Signal.tone 2 30000 in
      let link titles =
        List.iter
          (fun title -> Ogg.Writer.start_link writer [("TITLE", title)])
          titles;
        Ogg.Writer.encode writer samples 0 30000
      in
      let first = link ["dropped"; "first"] in
      Check.that (first.link_start = Some 0) "%s: the first link" name;
      let same = Ogg.Writer.encode writer samples 0 30000 in
      Check.that (same.link_start = None) "%s: the same link" name;
      let second = link ["dropped"; "also dropped"; "second"] in
      Ogg.Writer.start_link writer [("TITLE", "without samples")];
      let last = Ogg.Writer.finish writer in
      Check.that (last.link_start = None) "%s: no link at the end" name;
      let start = Option.get second.link_start in
      let size = String.length second.data in
      let links =
        [
          ( "first",
            60000,
            first.data ^ same.data ^ String.sub second.data 0 start );
          ( "second",
            30000,
            String.sub second.data start (size - start) ^ last.data );
        ]
      in
      List.iter
        (fun (title, length, data) ->
          let tags =
            Reference.probe data ~suffix:".ogg"
              "-show_entries stream_tags=title -of csv=p=0"
          in
          Check.that
            (String.trim tags = title)
            "%s: %s has the title %S" name title tags;
          Check.equal_int ~expected:length
            (Reference.length ~codec:name ~channels:2 data)
            "%s: length of %s" name title)
        links;
      let chained =
        String.concat "" (List.map (fun (_, _, data) -> data) links)
      in
      let played = Subject.decode Subject.vorbis chained in
      let link = `Link (name, 2, 48000) in
      Subject.check_summary
        ~expected:[link; `Audio 60000; link; `Audio 30000]
        played.summary "%s: the chained stream" name;
      Check.that
        (List.map (fun (link : Subject.link) -> link.comments) played.links
        = [[("TITLE", "first")]; [("TITLE", "second")]])
        "%s: comments of the links" name)
    encoders;
  Check.finish ()
