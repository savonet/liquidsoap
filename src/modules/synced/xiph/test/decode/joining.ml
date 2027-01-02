open Support

let () =
  List.iter
    (fun (codec : Subject.codec) ->
      let writer = codec.create ~page_size:1000 ~channels:2 ~rate:48000 () in
      let samples = Signal.noise 2 48000 in
      let first = writer.encode samples 0 48000 in
      let header = writer.header () in
      let audio =
        String.sub first (String.length header)
          (String.length first - String.length header)
      in
      let audio = audio ^ writer.encode samples 0 48000 in
      let audio = audio ^ writer.finish () in
      let pages = Pages.walk audio in
      let whole =
        Subject.only_audio codec (Subject.decode codec (header ^ audio))
      in
      List.iteri
        (fun index (page : Pages.t) ->
          if index > 0 && index mod 5 = 0 && index < List.length pages - 2 then (
            let rest =
              String.sub audio page.offset (String.length audio - page.offset)
            in
            let reader = codec.open_reader ~seekable:false (header ^ rest) in
            Check.that (reader.position () = 0.) "%s: starts at 0" codec.name;
            let played = Subject.play reader in
            let joined = Subject.only_audio codec played in
            let length = Signal.length joined in
            let expected = Signal.sub whole (96000 - length) length in
            let settled = min length 8000 in
            let distance =
              Signal.distance
                (Signal.sub joined settled (length - settled))
                (Signal.sub expected settled (length - settled))
            in
            Check.that
              (distance <= codec.tolerance)
              "%s: from page %d, %g off" codec.name index distance;
            Check.that
              (Float.abs (reader.position () -. (float length /. 48000.)) < 1e-9)
              "%s: position at the end" codec.name))
        pages)
    Subject.in_ogg;
  (* A first page that says to drop its first samples, as when a stream is cut. *)
  let data = Subject.encode Subject.vorbis ~rate:48000 (Signal.noise 2 20000) in
  let whole =
    Subject.only_audio Subject.vorbis (Subject.decode Subject.vorbis data)
  in
  let cut =
    String.concat ""
      (List.map
         (fun (page : Pages.t) ->
           if page.granulepos > 0L then
             Pages.remake page ~granulepos:(Int64.sub page.granulepos 700L)
           else Pages.raw data page)
         (Pages.walk data))
  in
  let reader = Subject.vorbis.open_reader cut in
  Check.that
    (reader.duration () = Some (19300. /. 48000.))
    "duration of a stream cut at its start";
  let audio = Subject.only_audio Subject.vorbis (Subject.play reader) in
  Check.that (audio = Signal.sub whole 700 19300) "a stream cut at its start";
  Check.finish ()
