open Support

let play data = Subject.decode Subject.vorbis data

let others { Subject.links; _ } =
  List.map (fun (link : Subject.link) -> link.others) links

(* ffmpeg changes the positions of audio pages that it copies, so it only makes the
   video. *)
let video =
  Reference.with_files [".ogv"] (function
    | [file] ->
        Reference.run
          (Printf.sprintf
             "%s -f lavfi -i testsrc=size=64x64:rate=25:duration=2 -c:v \
              libtheora -f ogg %s"
             Reference.ffmpeg file);
        let data = Reference.read_file file in
        let first, rest = Mux.split (Pages.walk data) in
        (Pages.raw data (List.hd first), List.map (Pages.raw data) rest)
    | _ -> assert false)

let () =
  List.iter
    (fun (codec : Subject.codec) ->
      let data = Subject.encode codec ~rate:48000 (Signal.tone 2 96000) in
      let alone = play data in
      let check name expected data =
        let played = play data in
        Subject.check_summary ~expected:alone.summary played.summary "%s, %s"
          codec.name name;
        Check.that (played.audio = alone.audio) "%s, %s: audio" codec.name name;
        Check.that
          (others played = [expected])
          "%s, %s: other streams are %s" codec.name name
          (String.concat "; " (List.concat (others played)))
      in
      check "alone" [] data;
      check "with video" ["theora"] (Mux.beside ~before:[video] data);
      let skeleton =
        Mux.other_stream ~first:"fishead\000rest" ~size:30 ~serial:1 2
      in
      let unknown = Mux.other_stream ~serial:2 40 in
      let second =
        Mux.other_stream ~first:"OpusHead\001\002rest of it" ~serial:3 5
      in
      check "with a skeleton and an unknown stream"
        ["skeleton"; "unknown"; "opus"]
        (Mux.beside ~before:[skeleton; unknown] ~after:[second] data))
    Subject.in_ogg;
  let link = Subject.encode Subject.opus ~rate:48000 (Signal.tone 1 5000) in
  let first, rest = Mux.other_stream ~serial:9 5 in
  let no_audio = String.concat "" (first :: rest) in
  let opus = `Link ("opus", 1, 48000) in
  Subject.check_summary
    ~expected:[opus; `Audio 5000; `Skipped; opus; `Audio 5000]
    (play (link ^ no_audio ^ link)).summary "a link without audio";
  Check.raises Check.refused
    (fun () -> play (no_audio ^ link))
    "a first link without audio";
  Check.finish ()
