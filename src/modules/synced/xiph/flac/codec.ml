type config = {
  channels : int;
  sample_rate : int;
  bits_per_sample : int;
  compression : int;
}

type picture = { mime_type : string; data : string }
type encoder
type decoder

external create_encoder :
  config -> int -> string array -> picture option -> encoder
  = "xiph_flac_create_encoder"

external close_encoder : encoder -> unit = "xiph_flac_close_encoder"
external take_output : encoder -> string = "xiph_flac_take_output"

external encode : encoder -> float array array -> int -> int -> unit
  = "xiph_flac_encode"

external finish : encoder -> string = "xiph_flac_finish"

external create_decoder : string -> int -> int -> decoder
  = "xiph_flac_create_decoder"

external close_decoder : decoder -> unit = "xiph_flac_close_decoder"

external decode :
  decoder -> bytes -> int -> int -> int -> float array array * int
  = "xiph_flac_decode"

let invalid reason = raise (Contract.Invalid_configuration reason)

let check { channels; sample_rate; bits_per_sample; compression } =
  Contract.check_range "channels" channels 1 8;
  Contract.check_range "sample_rate" sample_rate 1 655350;
  Contract.check_range "compression" compression 0 8;
  if not (List.mem bits_per_sample [8; 12; 16; 20; 24; 32]) then
    invalid
      (Printf.sprintf "bits_per_sample is %d, not one of 8, 12, 16, 20, 24, 32"
         bits_per_sample)

(* A block holds less than 16 MiB, its other fields included. *)
let writable_picture { data; mime_type } =
  String.length data + String.length mime_type <= Comments.max_size - 32
  && not (String.contains mime_type '\000')

let check_picture picture =
  if not (writable_picture picture) then
    invalid
      "the picture is larger than a FLAC block, or its MIME type is not valid"

let create_encoder ?serial ~comments ?picture config =
  check config;
  Option.iter check_picture picture;
  try
    create_encoder config
      (Option.value ~default:(-1) serial)
      (Array.of_list (Comments.entries comments))
      picture
  with Failure reason -> invalid reason

(* Bounds what is converted and kept for one call of libFLAC. *)
let max_samples = 4096

let encode encoder samples offset length =
  let rec encode_from position =
    let remaining = offset + length - position in
    if remaining > 0 then (
      let count = min max_samples remaining in
      encode encoder samples position count;
      encode_from (position + count))
  in
  encode_from offset

let create_decoder ({ Metadata.channels; bits_per_sample; _ } as info) =
  create_decoder (Metadata.stream_header info) channels bits_per_sample

let decode decoder { Frame.block_size; _ } data offset length =
  match decode decoder data offset length block_size with
    | _, -1 -> `Short
    | _, -2 -> `Damaged
    | samples, size -> `Frame (samples, size)
