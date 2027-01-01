open Support

let files =
  [
    ("vorbis", 44100, "-c:a libvorbis -q:a 4", ".ogg");
    ("vorbis", 48000, "-c:a libvorbis -q:a 4 -page_duration 100000", ".ogg");
    ("opus", 48000, "-c:a libopus -b:a 96k", ".ogg");
    ("opus", 48000, "-c:a libopus -b:a 96k -frame_duration 60", ".ogg");
    ("flac", 44100, "-c:a flac -sample_fmt s16", ".oga");
    ("flac", 96000, "-c:a flac -sample_fmt s32", ".oga");
    ("native", 44100, "-c:a flac -sample_fmt s16", ".flac");
    ("native", 96000, "-c:a flac -sample_fmt s32", ".flac");
  ]

let () =
  List.iter
    (fun (name, rate, options, suffix) ->
      let samples = Signal.tone ~rate 2 (rate * 2) in
      let data =
        Reference.encode ~suffix ~rate
          ~options:(options ^ " -metadata title=Here")
          samples
      in
      let codec =
        List.find (fun (codec : Subject.codec) -> codec.name = name) Subject.all
      in
      let played = Subject.decode codec data in
      let audio = Subject.only_audio codec played in
      let theirs = Reference.decode ~suffix ~channels:2 data in
      Check.equal_int ~expected:(rate * 2) (Signal.length audio) "%s %d: length"
        name rate;
      let distance = Signal.distance audio theirs in
      Check.that (distance < 1e-4) "%s %d: %g from ffmpeg" name rate distance;
      Check.that
        (List.exists
           (fun (key, value) ->
             String.lowercase_ascii key = "title" && value = "Here")
           (List.hd played.links).comments)
        "%s %d: comments" name rate)
    files;
  Check.finish ()
