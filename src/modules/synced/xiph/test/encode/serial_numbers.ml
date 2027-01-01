open Support

let serials links =
  let writer =
    Ogg.Writer.create
      (Opus.encoder (Opus.default ~channels:1 ~sample_rate:8000))
  in
  let samples = Signal.silence 1 10 in
  let data = Buffer.create 100000 in
  for _ = 1 to links do
    Ogg.Writer.start_link writer [];
    Buffer.add_string data (Ogg.Writer.encode writer samples 0 10).data
  done;
  Buffer.add_string data (Ogg.Writer.finish writer).data;
  List.filter_map
    (fun (page : Pages.t) -> if Pages.bos page then Some page.serial else None)
    (Pages.walk (Buffer.contents data))

let () =
  let first = serials 1000 and second = serials 1 in
  Check.equal_int ~expected:1000 (List.length first) "links";
  Check.equal_int ~expected:1000
    (List.length (List.sort_uniq compare first))
    "different serial numbers";
  Check.that (not (List.mem (List.hd second) first)) "another run differs";
  Check.finish ()
