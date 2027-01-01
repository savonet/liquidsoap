open Support

(* Each input leads back to the object that reads it. *)
type holder = { mutable held : Obj.t; data : string; mutable position : int }

let holder data = { held = Obj.repr 0; data; position = 0 }

let read holder buffer offset length =
  ignore (Sys.opaque_identity holder.held);
  let count = min length (String.length holder.data - holder.position) in
  Bytes.blit_string holder.data holder.position buffer offset count;
  holder.position <- holder.position + count;
  count

let objects =
  let data codec = Subject.encode codec ~rate:48000 (Signal.noise 2 20000) in
  let reader codec ~events =
    let data = data codec in
    fun () ->
      let holder = holder data in
      let reader =
        Ogg.Reader.create ~decoders:Subject.decoders
          { read = read holder; seekable = None }
      in
      holder.held <- Obj.repr reader;
      for _ = 1 to events do
        ignore (Ogg.Reader.read reader)
      done;
      Obj.repr reader
  in
  let decoder ~events =
    let data = data Subject.native in
    fun () ->
      let holder = holder data in
      let decoder =
        Flac.Decoder.create { read = read holder; seekable = None }
      in
      holder.held <- Obj.repr decoder;
      for _ = 1 to events do
        ignore (Flac.Decoder.read decoder)
      done;
      Obj.repr decoder
  in
  let writer encoder () =
    let writer = Ogg.Writer.create encoder in
    ignore (Ogg.Writer.encode writer (Signal.silence 1 5000) 0 5000);
    Obj.repr writer
  in
  List.concat_map
    (fun (codec : Subject.codec) ->
      [
        (codec.name ^ " reader, halfway", reader codec ~events:3);
        (codec.name ^ " reader, at the end", reader codec ~events:1000);
      ])
    Subject.in_ogg
  @ [
      ("native decoder, halfway", decoder ~events:2);
      ("native decoder, at the end", decoder ~events:1000);
      ("vorbis writer", writer (Subject.vorbis_encoder ~channels:1 ~rate:48000));
      ("opus writer", writer (Subject.opus_encoder ~channels:1 ~rate:48000));
      ("flac writer", writer (Subject.flac_encoder ~channels:1 ~rate:48000));
      ( "native encoder",
        fun () ->
          let encoder =
            Flac.Encoder.create (Flac.default ~channels:1 ~sample_rate:48000)
          in
          ignore (Flac.Encoder.encode encoder (Signal.silence 1 5000) 0 5000);
          Obj.repr encoder );
    ]

let () =
  List.iter
    (fun (name, make) ->
      let collected = ref 0 in
      for _ = 1 to 50 do
        Gc.finalise_last (fun () -> incr collected) (make ())
      done;
      Gc.full_major ();
      Gc.full_major ();
      (* One can still be in a register. *)
      Check.that (!collected >= 49) "%s: %d of 50 were collected" name
        !collected;
      Memory.check_flat name ~warm_up:150
        ~count:(if String.starts_with ~prefix:"opus" name then 4000 else 1000)
        ~limit:40_000_000
        (fun () -> ignore (Sys.opaque_identity (make ()))))
    objects;
  Check.finish ()
