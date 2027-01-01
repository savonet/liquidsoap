open Support

(* What comes out for the first samples of a stream cannot depend on the cuts after
   them, so a page held back shows as a difference. *)
let output_lengths (codec : Subject.codec) ~cut samples =
  let writer = codec.create ~page_size:300 ~channels:2 ~rate:48000 () in
  let length = Signal.length samples in
  let rec encode offset written =
    if offset >= length then []
    else (
      let data = writer.encode samples offset cut in
      let written = written + String.length data in
      (offset + cut, written) :: encode (offset + cut) written)
  in
  let lengths = encode 0 0 in
  writer.close_writer ();
  lengths

let last_position data =
  List.fold_left
    (fun last (page : Pages.t) -> max last (Int64.to_int page.granulepos))
    0 (Pages.walk data)

let () =
  List.iter
    (fun (codec : Subject.codec) ->
      let samples = Signal.noise 2 96000 in
      let coarse = output_lengths codec ~cut:32000 samples in
      let fine = output_lengths codec ~cut:500 samples in
      List.iter
        (fun (offset, written) ->
          Check.equal_int ~expected:(List.assoc offset fine) written
            "%s: bytes after %d samples" codec.name offset)
        coarse;
      if codec.name <> "native" then (
        let writer = codec.create ~page_size:1 ~channels:2 ~rate:48000 () in
        let position = last_position (writer.encode samples 0 96000) in
        writer.close_writer ();
        Check.that
          (96000 - position < 20000)
          "%s: only %d samples of 96000 are out" codec.name position))
    Subject.all;
  List.iter
    (fun (codec : Subject.codec) ->
      let writer = codec.create ~page_size:1 ~channels:2 ~rate:48000 () in
      let samples = Signal.noise 2 480000 in
      Memory.check_flat ~warm_up:5 ~count:20 codec.name ~limit:20_000_000
        (fun () -> ignore (writer.encode samples 0 480000)))
    [Subject.vorbis; Subject.opus];
  Check.finish ()
