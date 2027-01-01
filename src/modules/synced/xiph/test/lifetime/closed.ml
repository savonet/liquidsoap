open Support

let parameters = Ogg.Codec.Pager.parameters ~page_size:4096 ~page_duration:1.

(* What each codec keeps in C memory, once it is closed. The results still lead to
   it, so that only closing can free it. *)
let closed (codec : Subject.codec) data =
  let samples = Signal.silence 2 1000 in
  if codec.name = "native" then (
    let encoder =
      Flac.Encoder.create (Flac.default ~channels:2 ~sample_rate:48000)
    in
    ignore (Flac.Encoder.encode encoder samples 0 1000);
    Flac.Encoder.close encoder;
    let _, input = Double.flac data in
    let decoder = Flac.Decoder.create input in
    Flac.Decoder.close decoder;
    Obj.repr (encoder, decoder))
  else (
    let encoder =
      (match codec.name with
        | "vorbis" -> Subject.vorbis_encoder
        | "opus" -> Subject.opus_encoder
        | _ -> Subject.flac_encoder)
        ~channels:2 ~rate:48000
    in
    let _, running = encoder.start ~serial:1 parameters [] in
    ignore (running.encode samples 0 1000);
    running.close ();
    let decoder =
      List.find
        (fun (decoder : Ogg.Codec.Decoder.t) -> decoder.name = codec.name)
        Subject.decoders
    in
    let instance = decoder.create () in
    let is_last packet =
      match instance.header packet with
        | `More -> false
        | `Ready _ | `Ready_before _ -> true
        | `Refused reason -> Check.fail "%s: %s" codec.name reason
    in
    Check.that
      (List.exists is_last (Pages.packets (Pages.walk data)))
      "%s: headers" codec.name;
    instance.close ();
    Obj.repr (running, instance))

let check_memory (codec : Subject.codec) =
  let data = Subject.encode codec ~rate:48000 (Signal.silence 2 1000) in
  let kept = ref [] in
  Memory.check_flat ~warm_up:100 ~count:1500 ~measure:Memory.outside_ocaml
    codec.name ~limit:20_000_000 (fun () -> kept := closed codec data :: !kept);
  ignore (Sys.opaque_identity !kept)

let () =
  List.iter
    (fun (codec : Subject.codec) ->
      let data = Subject.encode codec ~rate:48000 (Signal.noise 2 20000) in
      let samples = Signal.silence 2 10 in
      let writer = codec.create ~channels:2 ~rate:48000 () in
      ignore (writer.encode samples 0 10);
      writer.close_writer ();
      writer.close_writer ();
      List.iter
        (fun (name, f) ->
          Check.raises Check.closed f "%s: %s once closed" codec.name name)
        [
          ("encode", fun () -> writer.encode samples 0 10);
          ("finish", writer.finish);
          ("header", writer.header);
        ];
      List.iter
        (fun events ->
          let reader = codec.open_reader data in
          for _ = 1 to events do
            ignore (reader.read ())
          done;
          reader.close ();
          let calls = reader.counters.calls in
          reader.close ();
          let check name f =
            Check.raises Check.closed f "%s: %s once closed" codec.name name
          in
          check "read" reader.read;
          check "position" reader.position;
          check "duration" reader.duration;
          check "can_seek" reader.can_seek;
          check "seek" (fun () -> reader.seek 0.);
          Check.equal_int ~expected:calls reader.counters.calls
            "%s: the input is left alone" codec.name)
        [0; 2; 1000])
    Subject.all;
  List.iter check_memory Subject.all;
  Check.finish ()
