open Support

let block ?(last = false) kind content =
  let header = Bytes.create 4 in
  Bytes.set_int32_be header 0
    (Int32.of_int
       ((if last then 0x80000000 else 0)
       lor (kind lsl 24) lor String.length content));
  Bytes.to_string header ^ content

let comments entries =
  let string s =
    let length = Bytes.create 4 in
    Bytes.set_int32_le length 0 (Int32.of_int (String.length s));
    Bytes.to_string length ^ s
  in
  let count = Bytes.create 4 in
  Bytes.set_int32_le count 0 (Int32.of_int (List.length entries));
  string "" ^ Bytes.to_string count ^ String.concat "" (List.map string entries)

let () =
  let codec = Subject.native in
  let writer = codec.create ~channels:1 ~rate:48000 () in
  let data = writer.encode (Signal.noise 1 20000) 0 20000 in
  let header = String.length (writer.header ()) in
  let data = data ^ writer.finish () in
  let frames = String.sub data header (String.length data - header) in
  let stream_info = String.sub data 8 34 in
  let start = "fLaC" ^ block 0 stream_info in
  let check name ?(expected = [`Audio 20000]) expected_comments blocks =
    let played = Subject.decode codec (start ^ blocks ^ frames) in
    Subject.check_summary
      ~expected:(`Link ("native", 1, 48000) :: expected)
      played.summary "%s" name;
    Check.that
      ((List.hd played.links).comments = expected_comments)
      "%s: comments" name
  in
  check "no comments" [] (block ~last:true 1 (String.make 100 '\000'));
  check "two blocks of comments"
    [("A", "1"); ("a", "2")]
    (block 4 (comments ["A=1"; "a=2"]) ^ block ~last:true 4 (comments ["B=3"]));
  check "no equals sign"
    [("A", "b=c")]
    (block ~last:true 4 (comments ["nothing"; "A=b=c"]));
  check "a damaged picture"
    [("A", "1")]
    (block 4 (comments ["A=1"]) ^ block ~last:true 6 "\255\255\255\255");
  check "a last block longer than the input" []
    ~expected:[`Audio 20000]
    "\x86\xff\xff\xff";
  let only = "fLaC" ^ block ~last:true 0 stream_info ^ frames in
  Check.equal_int ~expected:20000
    (Signal.length (List.hd (Subject.decode codec only).audio))
    "STREAMINFO alone";
  List.iter
    (fun (name, stream_info) ->
      Check.raises Check.refused
        (fun () ->
          Subject.decode codec ("fLaC" ^ block ~last:true 0 stream_info ^ frames))
        "%s" name)
    [
      ("a short STREAMINFO", String.sub stream_info 0 33);
      ("an empty STREAMINFO", String.make 34 '\000');
    ];
  Check.finish ()
