open Support

let refused name f = Check.raises Check.invalid_configuration f "%s" name

let () =
  let vorbis ?(channels = 2) ?(rate = 44100) bitrate () =
    Vorbis.encoder { channels; sample_rate = rate; bitrate }
  in
  let managed ?minimum ?nominal ?maximum () =
    Vorbis.Managed { nominal; minimum; maximum }
  in
  List.iter
    (fun (name, f) -> refused ("vorbis, " ^ name) f)
    [
      ("no channel", vorbis ~channels:0 (Quality 0.5));
      ("9 channels", vorbis ~channels:9 (Quality 0.5));
      ("rate of 0", vorbis ~rate:0 (Quality 0.5));
      ("rate over 2^32", vorbis ~rate:((1 lsl 32) + 44100) (Quality 0.5));
      ("quality over 1", vorbis (Quality 1.1));
      ("quality of nan", vorbis (Quality nan));
      ("no bit rate", vorbis (managed ()));
      ("bit rate of 0", vorbis (managed ~nominal:0 ()));
      ("unordered", vorbis (managed ~minimum:128000 ~nominal:64000 ()));
      ("unreachable", vorbis ~rate:8000 (managed ~nominal:2_000_000 ()));
    ];
  let opus change () =
    Opus.encoder (change (Opus.default ~channels:2 ~sample_rate:48000))
  in
  List.iter
    (fun (name, change) -> refused ("opus, " ^ name) (opus change))
    [
      ("3 channels", fun config -> { config with Opus.channels = 3 });
      ("44100 Hz", fun config -> { config with Opus.sample_rate = 44100 });
      ("bitrate of 499", fun c -> { c with Opus.bitrate = `Bits_per_second 499 });
      ( "bitrate over 2^32",
        fun c -> { c with Opus.bitrate = `Bits_per_second ((1 lsl 32) + 64000) }
      );
      ("complexity of 11", fun c -> { c with Opus.complexity = Some 11 });
    ];
  let flac = Flac.default ~channels:2 ~sample_rate:44100 in
  List.iter
    (fun (name, config, picture) ->
      refused ("native, " ^ name) (fun () ->
          Flac.Encoder.create ?picture config);
      refused ("flac, " ^ name) (fun () -> Flac_ogg.encoder ?picture config))
    [
      ("9 channels", { flac with channels = 9 }, None);
      ("channels over 2^32", { flac with channels = (1 lsl 32) + 2 }, None);
      ("15 bits", { flac with bits_per_sample = 15 }, None);
      ("compression of 9", { flac with compression = 9 }, None);
      ("out of the subset", { flac with sample_rate = 100001 }, None);
      ("rate of 655351", { flac with sample_rate = 655351 }, None);
      ("bad picture", flac, Some { Flac.mime_type = "image/\001"; data = "x" });
      ( "large picture",
        flac,
        Some { Flac.mime_type = "image/png"; data = String.make (1 lsl 24) 'x' }
      );
    ];
  let encoder = Subject.vorbis_encoder ~channels:1 ~rate:48000 in
  List.iter
    (fun (page_size, page_duration) ->
      refused "vorbis, pages"
        (Subject.paged_vorbis ?page_size ?page_duration ~channels:1 ~rate:48000);
      refused "opus, pages"
        (Subject.paged_opus ?page_size ?page_duration ~channels:1 ~rate:48000))
    [(Some 0, None); (Some 65026, None); (None, Some 0.); (None, Some nan)];
  let bad =
    [
      ("", "empty key");
      ("A=B", "equals in key");
      ("A\031", "control in key");
      ("A~", "tilde in key");
      ("TITLE", "nul \000");
      ("TITLE", "not UTF-8 \xff");
      ("TITLE", String.make (1 lsl 24) 'x');
    ]
  in
  List.iter
    (fun comment ->
      let key = fst comment in
      Check.raises Check.invalid_comment
        (fun () -> Flac.Encoder.create ~comments:[("A", "a"); comment] flac)
        "native: comment %S" key;
      List.iter
        (fun writable_comments ->
          Check.that
            (writable_comments [("A", "a"); comment; ("a}", "é\n")]
            = ([("A", "a"); ("a}", "é\n")], [key]))
            "only %S is dropped" key)
        [Ogg.writable_comments; Flac.writable_comments])
    bad;
  let half = String.make (1 lsl 23) 'x' in
  Check.that
    (Flac.writable_comments [("A", half); ("B", half); ("C", "c")]
    = ([("A", half); ("C", "c")], ["B"]))
    "comments that do not fit together";
  let picture size =
    { Flac.mime_type = "image/png"; data = String.make size 'x' }
  in
  List.iter
    (fun (size, expected) ->
      let picture = picture size in
      let accepted =
        match Flac.Encoder.create ~picture flac with
          | encoder ->
              Flac.Encoder.close encoder;
              true
          | exception Flac.Invalid_configuration _ -> false
      in
      Check.that
        (accepted = expected && Flac.writable_picture picture = expected)
        "a picture of %d bytes" size)
    [((1 lsl 24) - 100, true); (1 lsl 24, false)];
  List.iter
    (fun (codec : Subject.codec) ->
      let writer = codec.create ~channels:1 ~rate:48000 () in
      ignore (writer.encode (Signal.silence 1 10) 0 10))
    Subject.all;
  List.iter
    (fun encoder ->
      let writer = Ogg.Writer.create encoder in
      Ogg.Writer.start_link writer [("TITLE", "kept")];
      List.iter
        (fun comment ->
          Check.raises Check.invalid_comment
            (fun () -> Ogg.Writer.start_link writer [comment])
            "comment %S" (fst comment))
        bad;
      let samples = Signal.tone 1 5000 in
      let data = (Ogg.Writer.encode writer samples 0 5000).data in
      let data = data ^ (Ogg.Writer.finish writer).data in
      let played = Subject.decode Subject.vorbis data in
      Check.that
        ((List.hd played.links).comments = [("TITLE", "kept")])
        "the writer is as before the refusals")
    [
      encoder;
      Subject.opus_encoder ~channels:1 ~rate:48000;
      Subject.flac_encoder ~channels:1 ~rate:48000;
    ];
  Check.finish ()
