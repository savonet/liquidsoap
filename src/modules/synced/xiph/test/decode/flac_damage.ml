open Support

let () =
  let codec = Subject.native in
  let length = 60000 in
  let writer = codec.create ~channels:2 ~rate:48000 () in
  let samples = Signal.noise 2 length in
  (* One frame for each output after the first. *)
  let outputs =
    List.init 14 (fun index -> writer.encode samples (index * 4096) 4096)
  in
  let header = String.length (writer.header ()) in
  let rest = writer.encode samples (14 * 4096) (length - (14 * 4096)) in
  let data = String.concat "" outputs ^ rest ^ writer.finish () in
  let whole = Subject.only_audio codec (Subject.decode codec data) in
  let sizes = List.map String.length outputs in
  let offset_of frame =
    List.fold_left ( + ) 0 (List.filteri (fun i _ -> i <= frame) sizes)
  in
  let start = offset_of 5 and stop = offset_of 6 in
  let link = `Link ("native", 2, 48000) in
  let expect name expected data =
    Subject.check_summary ~expected (Subject.decode codec data).summary "%s"
      name
  in
  let one_frame = [link; `Audio 20480; `Gap (Some 4096); `Audio 35424] in
  let changed at =
    let bytes = Bytes.of_string data in
    Bytes.set_uint8 bytes at (Bytes.get_uint8 bytes at lxor 0x10);
    Bytes.to_string bytes
  in
  List.iter
    (fun at ->
      expect
        (Printf.sprintf "a changed byte at %d" (at - start))
        one_frame (changed at))
    [start; start + 1; start + 3; start + 5; start + 1000; stop - 1];
  let before = String.sub data 0 start in
  let after = String.sub data stop (String.length data - stop) in
  expect "a missing frame" one_frame (before ^ after);
  let played = Subject.decode codec (changed (start + 1000)) in
  Check.that
    (played.audio
    = [Signal.concat 2 [Signal.sub whole 0 20480; Signal.sub whole 24576 35424]]
    )
    "the audio around a damaged frame";
  expect "the first frame"
    [link; `Gap (Some 4096); `Audio (length - 4096)]
    (changed (header + 1000));
  expect "the last frame"
    [link; `Audio 57344; `Gap None]
    (changed (String.length data - 100));
  expect "junk after the end, its length unknown"
    [link; `Audio length; `Gap None]
    (data ^ "TAG" ^ String.make 125 'x');
  let reader = codec.open_reader data in
  Check.that (reader.seek 0. = 0.) "a seek before the first read";
  Check.that
    ((Subject.play reader).audio = [whole])
    "a seek before the first read loses nothing";
  let id3 size =
    "ID3\004\000\000\000\000\002" ^ String.make 1 (Char.chr size)
  in
  expect "an ID3 tag" [link; `Audio length] (id3 44 ^ String.make 300 'x' ^ data);
  Check.finish ()
