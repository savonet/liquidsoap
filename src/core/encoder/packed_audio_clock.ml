type t = {
  header : Buffer.t;
  mutable skip : int;
  mutable base : int;
  mutable samplerate : int;
  mutable samples : int;
}

let create () =
  { header = Buffer.create 9; skip = 0; base = 0; samplerate = 0; samples = 0 }

let ticks ~samplerate samples =
  if samplerate = 0 then 0
  else samples * Lazy.Mutexed.force Frame.main_rate / samplerate

let time t = t.base + ticks ~samplerate:t.samplerate t.samples

let count_frame t ~samplerate ~samples ~length =
  if samplerate <> t.samplerate then (
    t.base <- time t;
    t.samplerate <- samplerate;
    t.samples <- 0);
  t.samples <- t.samples + samples;
  t.skip <- length - Buffer.length t.header;
  Buffer.clear t.header

let adts_samplerates =
  [|
    96000;
    88200;
    64000;
    48000;
    44100;
    32000;
    24000;
    22050;
    16000;
    12000;
    11025;
    8000;
    7350;
  |]

(* The header's rate is the core codec's: with SBR, each 1024-sample frame
   lasts as long as 2048 output samples. *)
let adts h =
  let byte i = Char.code (Buffer.nth h i) in
  let rate = (byte 2 lsr 2) land 0xf in
  let length = ((byte 3 land 3) lsl 11) lor (byte 4 lsl 3) lor (byte 5 lsr 5) in
  if rate >= Array.length adts_samplerates || length < 7 then `Invalid
  else `Frame (adts_samplerates.(rate), 1024 * ((byte 6 land 3) + 1), length)

let mpeg_samplerates = [| 44100; 48000; 32000 |]

let mpeg h =
  let byte i = Char.code (Buffer.nth h i) in
  let version =
    match (byte 1 lsr 3) land 3 with
      | 3 -> Some (`Mpeg_1, 1)
      | 2 -> Some (`Mpeg_2, 2)
      | 0 -> Some (`Mpeg_2_5, 4)
      | _ -> None
  in
  let bitrate_index = byte 2 lsr 4 and rate = (byte 2 lsr 2) land 3 in
  match version with
    | Some (version, divisor)
      when 0 < bitrate_index && bitrate_index < 15 && rate < 3 ->
        let samplerate = mpeg_samplerates.(rate) / divisor in
        let bitrate =
          List.nth (Mpeg_info_frame.bitrates version) (bitrate_index - 1)
        in
        let padding = (byte 2 lsr 1) land 1 in
        `Frame
          ( samplerate,
            (match version with `Mpeg_1 -> 1152 | _ -> 576),
            Mpeg_info_frame.frame_length ~version ~samplerate bitrate + padding
          )
    | _ -> `Invalid

(* Bytes 0 and 1 tell ADTS (layer 0) from MPEG Layer III (layer 1). *)
let parse t =
  let h = t.header in
  let byte i = Char.code (Buffer.nth h i) in
  let len = Buffer.length h in
  let result =
    if len < 2 then `Wait
    else if byte 0 <> 0xff then `Invalid
    else if byte 1 land 0xf6 = 0xf0 then if len < 7 then `Wait else adts h
    else if byte 1 land 0xe6 = 0xe2 then if len < 4 then `Wait else mpeg h
    else `Invalid
  in
  match result with
    | `Wait -> ()
    | `Frame (samplerate, samples, length) ->
        count_frame t ~samplerate ~samples ~length
    | `Invalid ->
        let rest = Buffer.sub h 1 (len - 1) in
        Buffer.clear h;
        Buffer.add_string h rest

let add_chunk t s off len =
  let pos = ref off and stop = off + len in
  while !pos < stop do
    if t.skip > 0 then (
      let n = min t.skip (stop - !pos) in
      t.skip <- t.skip - n;
      pos := !pos + n)
    else (
      Buffer.add_char t.header s.[!pos];
      incr pos;
      parse t)
  done

let add t bytes = Strings.iter (add_chunk t) bytes
