open Support

let u32 number =
  let bytes = Bytes.create 4 in
  Bytes.set_int32_le bytes 0 (Int32.of_int number);
  Bytes.to_string bytes

let replace_packets (codec : Subject.codec) ~number packets =
  let data = Subject.encode codec ~rate:48000 (Signal.noise 1 20000) in
  String.concat ""
    (List.map
       (fun (page : Pages.t) ->
         if page.number = number then
           Pages.of_packets ~flags:page.flags ~granulepos:page.granulepos
             ~serial:page.serial ~number
             (packets (Pages.packets [page]))
         else Pages.raw data page)
       (Pages.walk data))

let plays (codec : Subject.codec) name data =
  let played = Subject.decode codec data in
  Check.equal_int ~expected:20000
    (Signal.length (Subject.only_audio codec played))
    "%s: %s" codec.name name;
  played

(* Vendor, then a count and entries. *)
let comments =
  let entry s = u32 (String.length s) ^ s in
  [
    ("an empty vendor", u32 0 ^ u32 1 ^ entry "A=1", [("A", "1")]);
    ("a vendor of -1", u32 (-1) ^ u32 0, []);
    ("a vendor of 2^31 - 1", u32 0x7fffffff ^ u32 0, []);
    ( "a length of -1",
      u32 0 ^ u32 2 ^ entry "A=1" ^ u32 (-1) ^ "B=2",
      [("A", "1")] );
    ( "a length of 2^31 - 1",
      u32 0 ^ u32 2 ^ entry "A=1" ^ u32 0x7fffffff ^ "B=2",
      [("A", "1")] );
    ("a count of -1", u32 0 ^ u32 (-1) ^ entry "A=1", [("A", "1")]);
    ("nothing", "", []);
    ("no count", u32 1 ^ "x", []);
  ]

let crafted_comments () =
  List.iter
    (fun (name, block, expected) ->
      let check codec data =
        let played = plays codec name data in
        Check.that
          ((List.hd played.links).comments = expected)
          "%s: %s: comments" codec.name name
      in
      check Subject.opus
        (replace_packets Subject.opus ~number:1 (fun _ -> ["OpusTags" ^ block]));
      check Subject.vorbis
        (replace_packets Subject.vorbis ~number:1 (function
          | _ :: setup -> ("\003vorbis" ^ block) :: setup
          | [] -> []));
      let flac_block =
        let bytes = Bytes.create 4 in
        Bytes.set_int32_be bytes 0
          (Int32.of_int (0x84000000 lor String.length block));
        Bytes.to_string bytes ^ block
      in
      check Subject.flac_ogg
        (replace_packets Subject.flac_ogg ~number:1 (fun _ -> [flac_block]));
      let native =
        Subject.encode Subject.native ~rate:48000 (Signal.noise 1 20000)
      in
      let header = 46 + String.get_uint16_be native 44 in
      check Subject.native
        (String.sub native 0 42 ^ flac_block
        ^ String.sub native header (String.length native - header)))
    comments

let refused name data =
  Check.raises Check.refused
    (fun () -> Subject.decode Subject.vorbis data)
    "%s" name

let short_first_packets () =
  List.iter
    (fun packet ->
      refused
        (Printf.sprintf "a first packet %S" packet)
        (Pages.of_packets ~flags:2 ~serial:1 ~number:0 [packet]
        ^ Pages.of_packets ~serial:1 ~number:1 ["x"]))
    [
      "\x7fFLAC\001\000\000\000";
      "\x7fFLAC\001\000\000\000fLaC";
      "OpusHead";
      "\001vorbis";
      "";
      "\x80theora";
      "fishead\000";
    ]

let wrong_frames () =
  let frame channels =
    let data =
      Subject.encode Subject.flac_ogg ~rate:48000 (Signal.tone channels 4096)
    in
    List.nth (Pages.packets (Pages.walk data)) 2
  in
  let data =
    replace_packets Subject.flac_ogg ~number:2 (fun packets ->
        frame 8 :: List.tl packets)
  in
  match (Subject.decode Subject.flac_ogg data).summary with
    | [`Link _; `Gap _; `Audio _] -> Check.that true "more channels"
    | summary ->
        Check.fail "a frame with more channels: %s" (Subject.describe summary)

(* 300 MB that never end a packet, made as they are read. *)
let endless_packet () =
  let data = Subject.encode Subject.opus ~rate:48000 (Signal.noise 1 20000) in
  let pages = Pages.walk data in
  let serial = (List.hd pages).serial in
  let body = String.make (255 * 255) 'z' in
  let segments = List.init 255 (fun _ -> 255) in
  let count = 300_000_000 / String.length body in
  let first = Mux.data_of data (List.filteri (fun i _ -> i < 3) pages) in
  let middle index =
    Pages.make
      ~flags:(if index = 0 then 0 else 1)
      ~granulepos:(-1L) ~serial ~number:(3 + index) ~segments body
  in
  let last =
    List.filteri (fun i _ -> i >= 3) pages
    |> List.map (fun (page : Pages.t) ->
        Pages.remake page ~number:(page.number + count))
    |> String.concat ""
  in
  let parts =
    Seq.append (Seq.return first)
      (Seq.append (Seq.init count middle) (Seq.return last))
  in
  let parts = ref parts and current = ref "" and position = ref 0 in
  let rec read buffer offset length =
    let available = String.length !current - !position in
    if available > 0 then (
      let count = min available length in
      Bytes.blit_string !current !position buffer offset count;
      position := !position + count;
      count)
    else (
      match !parts () with
        | Seq.Nil -> 0
        | Seq.Cons (part, rest) ->
            current := part;
            position := 0;
            parts := rest;
            read buffer offset length)
  in
  let before = Memory.resident () in
  let reader =
    Ogg.Reader.create ~decoders:Subject.decoders { read; seekable = None }
  in
  let largest = ref 0 in
  let rec play gaps =
    match Ogg.Reader.read reader with
      | End -> gaps
      | Gap _ ->
          largest := max !largest (Memory.resident () - before);
          play (gaps + 1)
      | _ -> play gaps
  in
  Check.equal_int ~expected:1 (play 0) "gaps for an endless packet";
  Check.that (!largest < 250_000_000) "an endless packet takes %d MB"
    (!largest / 1_000_000)

let extreme_positions () =
  List.iter
    (fun (codec : Subject.codec) ->
      let data =
        Subject.encode ~page_size:2000 codec ~rate:48000 (Signal.noise 1 40000)
      in
      List.iter
        (fun granulepos ->
          List.iter
            (fun only ->
              let changed =
                String.concat ""
                  (List.map
                     (fun (page : Pages.t) ->
                       if page.number >= 3 && only page then
                         Pages.remake page ~granulepos
                       else Pages.raw data page)
                     (Pages.walk data))
              in
              let reader = codec.open_reader changed in
              let played = Subject.play reader in
              let position = reader.position () in
              Check.that
                (Float.is_finite position && position >= 0.)
                "%s: a position of %f" codec.name position;
              (* All of it is trimmed when the end is at 0. *)
              Check.that
                (granulepos = 0L || played.audio <> [])
                "%s: audio" codec.name;
              let duration = Option.get (reader.duration ()) in
              Check.that
                (Float.is_finite duration && duration >= 0.)
                "%s: a duration of %f" codec.name duration;
              let reached = reader.seek 0.2 in
              Check.that (Float.is_finite reached) "%s: seek" codec.name;
              ignore (Subject.play reader))
            [
              (fun _ -> true);
              (fun page -> page.number = 5);
              (fun page -> Pages.eos page);
            ])
        [
          Int64.max_int;
          Int64.min_int;
          -2L;
          Int64.shift_left 1L 61;
          Int64.pred (Int64.shift_left 1L 61);
          Int64.shift_left 1L 62;
          0L;
        ])
    Subject.in_ogg

let same_serial () =
  let data = Subject.encode Subject.opus ~rate:48000 (Signal.noise 1 20000) in
  let other =
    Subject.encode Subject.vorbis ~rate:48000 (Signal.noise 1 20000)
  in
  let serial = (List.hd (Pages.walk data)).serial in
  let other =
    String.concat ""
      (List.map (fun page -> Pages.remake ~serial page) (Pages.walk other))
  in
  let all = data ^ other ^ data in
  let played = Subject.decode Subject.opus all in
  Subject.check_summary
    ~expected:
      [
        `Link ("opus", 1, 48000);
        `Audio 20000;
        `Link ("vorbis", 1, 48000);
        `Audio 20000;
        `Link ("opus", 1, 48000);
        `Audio 20000;
      ]
    played.summary "links that share a serial number";
  let reader = Subject.opus.open_reader all in
  ignore (reader.duration ());
  List.iter (fun time -> ignore (reader.seek time)) [0.1; 0.3; 0.9; 2.; 0.];
  ignore (Subject.play reader);
  Check.that true "searches end"

(* The same, when the first link does not end by itself. *)
let same_serial_unended () =
  let data = Subject.encode Subject.opus ~rate:48000 (Signal.noise 1 20000) in
  let pages = Pages.walk data in
  let unended =
    String.concat ""
      (List.map
         (fun (page : Pages.t) ->
           Pages.remake page ~flags:(page.flags land lnot 4))
         pages)
  in
  match (Subject.decode Subject.opus (unended ^ data)).summary with
    | [`Link _; `Audio _; `Link _; `Audio 20000] ->
        Check.that true "a link starts at its first page"
    | summary ->
        Check.fail "unended link, same serial number: %s"
          (Subject.describe summary)

let cases =
  [
    ("comments", crafted_comments);
    ("first_packets", short_first_packets);
    ("frames", wrong_frames);
    ("endless_packet", endless_packet);
    ("positions", extreme_positions);
    ( "serial_numbers",
      fun () ->
        same_serial ();
        same_serial_unended () );
  ]

let () =
  (List.assoc Sys.argv.(1) cases) ();
  Check.finish ()
