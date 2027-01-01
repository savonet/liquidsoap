(* A decoder whose callbacks lead back to it, as those of the ogg demuxer do, is
   collected once nothing else uses it. *)

let decoders = 50
let samples = 44100
let collected = Atomic.make 0

let encoded =
  let buf = Buffer.create 1024 in
  let encoder =
    Flac.Encoder.create ~write:(Buffer.add_bytes buf)
      {
        Flac.Encoder.channels = 2;
        bits_per_sample = 16;
        sample_rate = 44100;
        compression_level = None;
        total_samples = None;
      }
  in
  let pcm = Array.init samples (fun i -> sin (float i /. 10.)) in
  Flac.Encoder.process encoder [| pcm; pcm |];
  Flac.Encoder.finish encoder;
  Buffer.contents buf

let decode () =
  let position = ref 0 in
  let decoded = ref 0 in
  let self = ref None in
  Gc.finalise (fun _ -> Atomic.incr collected) self;
  let read buf ofs len =
    ignore (Sys.opaque_identity !self);
    let len = min len (String.length encoded - !position) in
    Bytes.blit_string encoded !position buf ofs len;
    position := !position + len;
    len
  in
  let write pcm = decoded := !decoded + Array.length pcm.(0) in
  let decoder, _, _ = Flac.Decoder.create ~read ~write () in
  self := Some decoder;
  while Flac.Decoder.state decoder <> `End_of_stream do
    Flac.Decoder.process decoder
  done;
  if !decoded <> samples then (
    Printf.printf "Decoded %d samples, expected %d\n" !decoded samples;
    exit 1)

let () =
  for _ = 1 to decoders do
    decode ()
  done;
  for _ = 1 to 3 do
    Gc.full_major ()
  done;
  (* The compiler may keep the last decoder reachable from the stack. *)
  let collected = Atomic.get collected in
  if collected < decoders - 1 then (
    Printf.printf "Collected %d decoders out of %d\n" collected decoders;
    exit 1)
