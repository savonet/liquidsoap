open Support

let encode (codec : Subject.codec) samples =
  Subject.encode ~page_size:3000 codec ~rate:48000 samples

let position_of_first codec data (page : Pages.t) =
  let before = String.sub data 0 page.offset in
  match (Subject.decode codec before).audio with
    | [audio] -> Signal.length audio
    | _ -> Check.fail "nothing before the damage"

(* One gap, whose length makes up for what is missing, and the same audio around. *)
let check_gap (codec : Subject.codec) name ~whole ~before
    { Subject.summary; audio; _ } =
  let total = Signal.length whole in
  match (summary, audio) with
    | [`Link _; `Audio first; `Gap (Some lost); `Audio last], [audio] ->
        Check.equal_int ~expected:total
          (first + lost + last)
          "%s, %s: audio and gap" codec.name name;
        Check.equal_int ~expected:before first "%s, %s: audio before" codec.name
          name;
        let settled = min last (if codec.tolerance = 0. then 0 else 8000) in
        let distance =
          Signal.distance
            (Signal.sub audio (first + settled) (last - settled))
            (Signal.sub whole (total - last + settled) (last - settled))
        in
        Check.that
          (distance <= codec.tolerance)
          "%s, %s: audio after, %g off" codec.name name distance
    | _ ->
        Check.fail "%s, %s: one gap expected, got %s" codec.name name
          (Subject.describe summary)

let () =
  List.iter
    (fun (codec : Subject.codec) ->
      let samples = Signal.noise 2 100000 in
      let data = encode codec samples in
      let whole = Subject.only_audio codec (Subject.decode codec data) in
      let pages = Pages.walk data in
      let page = List.nth pages (List.length pages / 2) in
      let next = page.offset + page.size in
      let before = String.sub data 0 page.offset in
      let after = String.sub data next (String.length data - next) in
      let audio_before = position_of_first codec data page in
      let check name data =
        let played = Subject.decode codec data in
        check_gap codec name ~whole ~before:audio_before played
      in
      check "a missing page" (before ^ after);
      let changed = Bytes.of_string data in
      let at = page.offset + 500 in
      Bytes.set_uint8 changed at (Bytes.get_uint8 changed at lxor 1);
      check "a changed byte" (Bytes.to_string changed);
      check "a page replaced with junk" (before ^ String.make 5000 'O' ^ after);
      List.iter
        (fun junk ->
          let played =
            Subject.decode codec (before ^ junk ^ Pages.raw data page ^ after)
          in
          Subject.check_summary
            ~expected:[`Link (codec.name, 2, 48000); `Audio 100000]
            played.summary "%s: junk between pages" codec.name;
          Check.that (played.audio = [whole]) "%s: audio with junk" codec.name)
        [String.make 3000 'x'; "OggS"; "OggS\000" ^ String.make 100 '\255'])
    Subject.in_ogg;
  Check.finish ()
