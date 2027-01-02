open Support

let header ?(version = 1) ?(channels = 2) ?(pre_skip = 312) ?(gain = 0)
    ?(family = 0) ?(extra = "") () =
  let buffer = Buffer.create 19 in
  Buffer.add_string buffer "OpusHead";
  Buffer.add_uint8 buffer version;
  Buffer.add_uint8 buffer channels;
  Buffer.add_uint16_le buffer pre_skip;
  Buffer.add_int32_le buffer 44100l;
  Buffer.add_int16_le buffer gain;
  Buffer.add_uint8 buffer family;
  Buffer.contents buffer ^ extra

let tags = "OpusTags\000\000\000\000\000\000\000\000"

(* The same audio packets behind another header. *)
let with_header data head =
  let pages = Pages.walk data in
  String.concat ""
    (List.map
       (fun (page : Pages.t) ->
         match page.number with
           | 0 -> Pages.of_packets ~flags:2 ~serial:page.serial ~number:0 [head]
           | 1 -> Pages.of_packets ~serial:page.serial ~number:1 [tags]
           | _ -> Pages.raw data page)
       pages)

let decode data =
  Subject.only_audio Subject.opus (Subject.decode Subject.opus data)

let () =
  let data = Subject.encode Subject.opus ~rate:48000 (Signal.tone 2 30000) in
  let whole = decode data in
  let with_header ?data:(source = data) head =
    decode (with_header source head)
  in
  Check.that (with_header (header ()) = whole) "the same header";
  let skipped = with_header (header ~pre_skip:1312 ()) in
  Check.that (skipped = Signal.sub whole 1000 29000) "a longer pre-skip";
  List.iter
    (fun gain ->
      let factor = 10. ** (float gain /. 5120.) in
      let audio = with_header (header ~gain ()) in
      let expected = Array.map (Array.map (( *. ) factor)) whole in
      let distance = Signal.distance audio expected in
      Check.that
        (distance < 1e-3 *. factor)
        "a gain of %d: %g off" gain distance)
    [256; -1536; 2048];
  let mono = Subject.encode Subject.opus ~rate:48000 (Signal.tone 1 30000) in
  let as_stereo = with_header ~data:mono (header ()) in
  Check.that
    (Array.length as_stereo = 2
    && Signal.length as_stereo = 30000
    && as_stereo.(0) = as_stereo.(1)
    && Signal.level as_stereo.(0) > 0.3)
    "mono packets in a stereo stream";
  let as_mono = with_header (header ~channels:1 ()) in
  Check.that
    (Array.length as_mono = 1 && Signal.length as_mono = 30000)
    "stereo packets in a mono stream";
  Check.that (with_header (header ~version:2 ()) = whole) "version 2";
  Check.that (with_header (header ~version:15 ()) = whole) "version 15";
  Check.that (with_header (header ~extra:"more" ()) = whole) "a longer header";
  List.iter
    (fun (name, head) ->
      Check.raises Check.refused (fun () -> with_header head) "%s" name)
    [
      ("version 16", header ~version:16 ());
      ("family 1", header ~family:1 ());
      ("no channel", header ~channels:0 ());
      ("3 channels", header ~channels:3 ());
      ("a short header", String.sub (header ()) 0 18);
    ];
  Check.finish ()
