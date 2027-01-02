open Support

exception Stop

let links (codec : Subject.codec) =
  Mux.chained ~rate:48000 codec
    (List.init 50 (fun seed -> Signal.noise ~seed 2 3000))

let samples = Signal.noise 2 3000
let check name f = Memory.check_flat name ~limit:30_000_000 f

let writer_links encoder name =
  let writer = Ogg.Writer.create encoder in
  check (name ^ ": links written") (fun () ->
      Ogg.Writer.start_link writer [("TITLE", String.make 1000 'x')];
      ignore (Ogg.Writer.encode writer samples 0 3000))

let () =
  writer_links (Subject.vorbis_encoder ~channels:2 ~rate:48000) "vorbis";
  writer_links (Subject.opus_encoder ~channels:2 ~rate:48000) "opus";
  writer_links (Subject.flac_encoder ~channels:2 ~rate:48000) "flac";
  List.iter
    (fun (codec : Subject.codec) ->
      (* One input that never ends. *)
      let data = links codec in
      let position = ref 0 in
      let read buffer offset length =
        let count = min length (String.length data - !position) in
        Bytes.blit_string data !position buffer offset count;
        position := (!position + count) mod String.length data;
        count
      in
      let reader =
        Ogg.Reader.create ~decoders:Subject.decoders { read; seekable = None }
      in
      check (codec.name ^ ": links read") (fun () ->
          let rec next_link () =
            match Ogg.Reader.read reader with
              | Link _ -> ()
              | Audio _ -> next_link ()
              | _ -> Check.fail "%s: a link was expected" codec.name
          in
          next_link ()))
    Subject.in_ogg;
  List.iter
    (fun (codec : Subject.codec) ->
      let data = Subject.encode codec ~rate:48000 samples in
      let calls = ref 0 in
      check (codec.name ^ ": exceptions in create") (fun () ->
          incr calls;
          let fault = 1 + (!calls mod 3) in
          match
            codec.open_reader ~chunk:30
              ~hook:(fun n -> if n = fault then raise Stop)
              data
          with
            | _ -> Check.fail "no exception"
            | exception Stop -> ());
      let armed = ref false in
      let reader =
        codec.open_reader ~chunk:100
          ~hook:(fun _ -> if !armed then raise Stop)
          data
      in
      check (codec.name ^ ": exceptions in read") (fun () ->
          armed := true;
          (match reader.seek 0.01 with _ -> () | exception Stop -> ());
          armed := false;
          ignore (reader.seek 0.01));
      let header = String.sub data 0 40 in
      check (codec.name ^ ": streams refused") (fun () ->
          match codec.open_reader header with
            | _ -> Check.fail "accepted"
            | exception _ -> ());
      check (codec.name ^ ": configurations refused") (fun () ->
          match codec.create ~channels:2 ~rate:1 () with
            | _ when codec.name = "opus" -> Check.fail "accepted"
            | writer -> writer.close_writer ()
            | exception exn ->
                if not (Check.invalid_configuration exn) then raise exn))
    Subject.all;
  check "flac: pictures refused" (fun () ->
      match
        Flac.Encoder.create
          ~picture:{ mime_type = "\001"; data = String.make 100000 'x' }
          (Flac.default ~channels:1 ~sample_rate:48000)
      with
        | _ -> Check.fail "accepted"
        | exception Flac.Invalid_configuration _ -> ());
  Check.finish ()
