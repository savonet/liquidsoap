open Support

(* Forms that older versions wrote, made by changing the pages of a stream. *)
let change data f =
  String.concat ""
    (List.concat_map
       (fun (page : Pages.t) -> f page (Pages.raw data page))
       (Pages.walk data))

let decode data =
  Subject.only_audio Subject.opus (Subject.decode Subject.opus data)

(* The last packet without its end, then an EOS page that holds no packet. *)
let empty_last_page ~last ~excess data =
  change data (fun page raw ->
      if Pages.eos page then
        [
          Pages.remake page ~flags:(page.flags land lnot 4) ~granulepos:last;
          Pages.make ~flags:4 ~granulepos:(Int64.add last excess)
            ~serial:page.serial ~number:(page.number + 1) ~segments:[] "";
        ]
      else [raw])

let () =
  List.iter
    (fun (codec : Subject.codec) ->
      let length = 30000 in
      let data = Subject.encode codec ~rate:48000 (Signal.noise 2 length) in
      let whole = Subject.only_audio codec (Subject.decode codec data) in
      (* Nothing trims the last packet, as its page is not flagged. *)
      let untrimmed =
        let changed =
          change data (fun page raw ->
              if Pages.eos page then
                [Pages.remake page ~flags:(page.flags land lnot 4)]
              else [raw])
        in
        Signal.length (Subject.only_audio codec (Subject.decode codec changed))
      in
      let pages = Pages.walk data in
      let last = (List.nth pages (List.length pages - 1)).granulepos in
      let last = Int64.add last (Int64.of_int (untrimmed - length)) in
      List.iter
        (fun excess ->
          let changed = empty_last_page ~last ~excess data in
          let reader = codec.open_reader changed in
          Check.equal_int ~expected:untrimmed
            (Float.to_int
               (Float.round (Option.get (reader.duration ()) *. 48000.)))
            "%s: duration with an empty last page" codec.name;
          let audio = Subject.only_audio codec (Subject.play reader) in
          Check.equal_int ~expected:untrimmed (Signal.length audio)
            "%s: all the audio" codec.name;
          Check.that
            (Signal.sub audio 0 length = whole)
            "%s: an empty last page, %Ld too far" codec.name excess)
        [0L; 1L];
      let skeleton =
        Pages.of_packets ~flags:2 ~serial:5 ~number:0
          ["fishead\000" ^ String.make 56 '\000']
        ^ Pages.make ~flags:4 ~serial:5 ~number:1 ~segments:[0] ""
      in
      List.iter
        (fun link ->
          let played = Subject.decode codec (link ^ data) in
          Check.that
            (Subject.only_audio codec played = whole)
            "%s: a first link that holds a skeleton" codec.name)
        [
          skeleton;
          Pages.of_packets ~flags:2 ~serial:5 ~number:0 ["fishead\000"]
          ^ Pages.make ~flags:4 ~serial:5 ~number:1 ~segments:[] "";
        ])
    Subject.in_ogg;

  let data = Subject.encode Subject.opus ~rate:48000 (Signal.noise 1 48000) in
  let whole = decode data in
  let pre_skip = 3840 in
  let longer =
    change data (fun page raw ->
        if page.number = 0 then (
          let head = Bytes.of_string page.body in
          Bytes.set_uint16_le head 10 pre_skip;
          [
            Pages.of_packets ~flags:2 ~serial:page.serial ~number:0
              [Bytes.to_string head];
          ])
        else [raw])
  in
  let dropped = pre_skip - 312 in
  Check.that
    (decode longer = Signal.sub whole dropped (48000 - dropped))
    "a pre-skip of 3840";

  (* No packet where there was silence: positions jump, and no audio is missing. *)
  let gone = 48000 in
  let count = ref 0 in
  let with_silence =
    change data (fun page raw ->
        if page.number < 2 then [raw]
        else (
          incr count;
          if !count > 2 then
            [
              Pages.remake page
                ~granulepos:(Int64.add page.granulepos (Int64.of_int gone));
            ]
          else [raw]))
  in
  Check.that (!count > 3) "enough pages";
  let reader = Subject.opus.open_reader with_silence in
  let second = List.nth (Pages.walk data) 3 in
  let boundary = Int64.to_int second.granulepos - 312 in
  (* Each position is that of its samples, those after the silence moved by it. *)
  let count = ref 0 in
  let read () =
    let event = reader.read () in
    (match event with
      | Subject.Audio samples ->
          count := !count + Signal.length samples;
          let expected = if !count < boundary then !count else !count + gone in
          if !count <> boundary then
            Check.equal_int ~expected
              (Float.to_int (Float.round (reader.position () *. 48000.)))
              "no packet for silence: position after %d samples" !count
      | _ -> ());
    event
  in
  let played = Subject.play { reader with read } in
  Subject.check_summary
    ~expected:[`Link ("opus", 1, 48000); `Audio 48000]
    played.summary "no packet for silence";
  Check.that
    (Subject.only_audio Subject.opus played = whole)
    "no packet for silence: audio";
  Check.that
    (Float.abs (reader.position () -. 2.) < 1e-6)
    "no packet for silence: position %f" (reader.position ());
  Check.finish ()
