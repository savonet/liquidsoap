open Support

(* With [-w], a missing MD5 is an error. *)
let verify ~ogg name data =
  let suffix = if ogg then ".oga" else ".flac" in
  Reference.with_files [suffix] (function
    | [file] ->
        Reference.write_file file data;
        Reference.run (Printf.sprintf "flac -s -w -t %s" file);
        Check.that true "%s: verified" name
    | _ -> assert false);
  let total =
    Reference.probe data ~suffix
      "-select_streams a:0 -show_entries stream=duration -of csv=p=0"
  in
  let seconds = float_of_string (String.trim total) in
  Check.that
    (Float.abs (seconds -. (50000. /. 48000.)) < 1e-5)
    "%s: a length of %s" name total

let () =
  let samples = Signal.noise 2 50000 in
  List.iter
    (fun bits_per_sample ->
      let config =
        { (Flac.default ~channels:2 ~sample_rate:48000) with bits_per_sample }
      in
      let encoder =
        Flac.Encoder.create
          ~comments:[("TITLE", String.make 70000 'x')]
          ~picture:{ mime_type = "image/png"; data = String.make 70000 'p' }
          config
      in
      let data = (Flac.Encoder.encode encoder samples 0 50000).data in
      let last = Flac.Encoder.finish encoder in
      let data = data ^ last.data in
      let position, bytes = Option.get last.rewrite in
      let name = Printf.sprintf "native, %d bits" bits_per_sample in
      Check.equal_int ~expected:50000
        (Signal.length (List.hd (Subject.decode Subject.native data).audio))
        "%s: without the rewrite" name;
      verify ~ogg:false name (Subject.apply_rewrite data position bytes);

      let writer = Ogg.Writer.create (Flac_ogg.encoder config) in
      let link = Ogg.Writer.encode writer samples 0 50000 in
      Ogg.Writer.start_link writer [("TITLE", String.make 70000 'x')];
      let second = Ogg.Writer.encode writer samples 0 50000 in
      let last = Ogg.Writer.finish writer in
      let data = link.data ^ second.data ^ last.data in
      let rewrite data { Ogg.Writer.rewrite; _ } =
        let position, bytes = Option.get rewrite in
        Subject.apply_rewrite data (Int64.to_int position) bytes
      in
      Check.that (link.rewrite = None) "%s: no rewrite yet" name;
      let data = rewrite (rewrite data second) last in
      ignore (Pages.walk data);
      Check.that
        (List.for_all
           (fun (page : Pages.t) -> page.checksum_ok)
           (Pages.walk data))
        "%s: checksums" name;
      let start = String.length link.data + Option.get second.link_start in
      verify ~ogg:true
        (Printf.sprintf "ogg, %d bits, link 1" bits_per_sample)
        (String.sub data 0 start);
      verify ~ogg:true
        (Printf.sprintf "ogg, %d bits, link 2" bits_per_sample)
        (String.sub data start (String.length data - start)))
    [8; 16; 24];
  Check.finish ()
