open Support

let replace count by =
  List.mapi (fun index packet ->
      if 2 <= index && index < 2 + count then by else packet)

let at_third f =
  List.mapi (fun index packet -> if index = 2 then f packet else packet)

(* The header still gives the length of the frame. *)
let changed packet =
  let bytes = Bytes.of_string packet in
  let last = Bytes.length bytes - 1 in
  Bytes.set_uint8 bytes last (Bytes.get_uint8 bytes last lxor 1);
  Bytes.to_string bytes

let refused =
  [
    ("an empty packet", replace 1 "");
    ("two empty packets", replace 2 "");
    ("a packet of junk", replace 1 "\255\255\255\255\255");
  ]

(* One packet per page would hide where in a page the damage is. *)
let () =
  List.iter
    (fun ((codec : Subject.codec), level, changes) ->
      let data =
        Subject.encode ~page_size:60000 ~page_duration:0.5 codec ~rate:48000
          (Signal.noise ~level 1 96000)
      in
      let pages = Pages.walk data in
      let whole = Subject.only_audio codec (Subject.decode codec data) in
      let target =
        List.find
          (fun (page : Pages.t) ->
            page.granulepos > 40000L
            && Pages.packets_ending page >= 5
            && (not (Pages.continued page))
            && not (Pages.eos page))
          pages
      in
      let packets = Pages.packets [target] in
      let with_packet change =
        String.concat ""
          (List.map
             (fun (page : Pages.t) ->
               if page.number = target.number then
                 Pages.of_packets ~flags:page.flags ~granulepos:page.granulepos
                   ~serial:page.serial ~number:page.number (change packets)
               else Pages.raw data page)
             pages)
      in
      List.iter
        (fun (name, change) ->
          let played = Subject.decode codec (with_packet change) in
          match played.summary with
            | [`Link _; `Audio first; `Gap (Some lost); `Audio last] ->
                Check.equal_int ~expected:96000
                  (first + lost + last)
                  "%s, %s: audio and gap" codec.name name;
                Check.that (lost < 10000) "%s, %s: lost %d" codec.name name lost;
                let audio = List.hd played.audio in
                Check.that
                  (Signal.sub audio 0 first = Signal.sub whole 0 first)
                  "%s, %s: audio before" codec.name name;
                let settled =
                  min last (if codec.tolerance = 0. then 0 else 8000)
                in
                let count = last - settled in
                Check.that
                  (Signal.distance
                     (Signal.sub audio (first + settled) count)
                     (Signal.sub whole (96000 - count) count)
                  <= codec.tolerance)
                  "%s, %s: audio after" codec.name name
            | summary ->
                Check.fail "%s, %s: got %s" codec.name name
                  (Subject.describe summary))
        changes)
    [
      (Subject.vorbis, 0.01, refused);
      (Subject.opus, 0.01, refused);
      (* Quiet enough for several frames in a page. *)
      (Subject.flac_ogg, 2e-5, ("a bad checksum", at_third changed) :: refused);
    ];
  Check.finish ()
