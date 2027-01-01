open Support

let encode config samples =
  let encoder = Flac.Encoder.create config in
  let data =
    (Flac.Encoder.encode encoder samples 0 (Signal.length samples)).data
  in
  data ^ (Flac.Encoder.finish encoder).data

let encode_ogg config samples =
  let writer = Ogg.Writer.create (Flac_ogg.encoder config) in
  let data =
    (Ogg.Writer.encode writer samples 0 (Signal.length samples)).data
  in
  data ^ (Ogg.Writer.finish writer).data

(* The integers, according to the flac program. *)
let integers_elsewhere ~bytes data =
  Reference.with_files [".flac"; ".raw"] (function
    | [file; raw] ->
        Reference.write_file file data;
        Reference.run
          (Printf.sprintf
             "flac -s -f -d --force-raw-format --endian=big --sign=signed -o \
              %s %s"
             raw file);
        let raw = Reference.read_file raw in
        Array.init
          (String.length raw / bytes)
          (fun index ->
            let rec read count number =
              if count = bytes then number
              else
                read (count + 1)
                  ((number lsl 8)
                  lor String.get_uint8 raw ((index * bytes) + count))
            in
            let shift = 63 - (8 * bytes) in
            (read 0 0 lsl shift) asr shift)
    | _ -> assert false)

let () =
  List.iter
    (fun bits_per_sample ->
      let scale = 1 lsl (bits_per_sample - 1) in
      let state = Random.State.make [| bits_per_sample |] in
      let integers =
        Array.init 5000 (function
          | 0 -> -scale
          | 1 -> scale - 1
          | 2 -> 0
          | 3 -> -1
          | 4 -> 1
          | _ -> Random.State.full_int state (2 * scale) - scale)
      in
      let samples =
        [| Array.map (fun x -> float x /. float scale) integers |]
      in
      let config =
        { (Flac.default ~channels:1 ~sample_rate:48000) with bits_per_sample }
      in
      let data = encode config samples in
      let audio codec data =
        Subject.only_audio codec (Subject.decode codec data)
      in
      let decoded = audio Subject.native data in
      Check.that (decoded = samples) "%d bits: decoded" bits_per_sample;
      Check.that
        (encode config decoded = data)
        "%d bits: encoded again" bits_per_sample;
      Check.that
        (audio Subject.flac_ogg (encode_ogg config samples) = samples)
        "%d bits: in Ogg" bits_per_sample;
      if bits_per_sample mod 8 = 0 then
        Check.that
          (integers_elsewhere ~bytes:(bits_per_sample / 8) data = integers)
          "%d bits: elsewhere" bits_per_sample)
    [8; 12; 16; 20; 24; 32];
  Check.finish ()
