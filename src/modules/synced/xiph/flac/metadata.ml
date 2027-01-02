type stream_info = {
  channels : int;
  sample_rate : int;
  bits_per_sample : int;
  total_samples : int option;
  block_size : int option;
  content : string;
}

let marker = "fLaC"
let header_length = 4
let stream_info_length = 34

type block = [ `Stream_info | `Comments | `Other | `Invalid ]

let block_type byte : block =
  match byte land 0x7f with
    | 0 -> `Stream_info
    | 4 -> `Comments
    | 127 -> `Invalid
    | _ -> `Other

let is_last byte = byte land 0x80 <> 0

let parse_header data offset =
  let header = Int32.to_int (String.get_int32_be data offset) in
  let byte = (header lsr 24) land 0xff in
  (block_type byte, is_last byte, header land 0xffffff)

let parse_stream_info data offset =
  let content = String.sub data offset stream_info_length in
  let packed = String.get_int64_be content 10 in
  let field shift bits =
    Int64.to_int (Int64.shift_right_logical packed shift) land ((1 lsl bits) - 1)
  in
  let minimum = String.get_uint16_be content 0 in
  let maximum = String.get_uint16_be content 2 in
  let sample_rate = field 44 20 in
  let bits_per_sample = field 36 5 + 1 in
  let total = field 0 36 in
  if minimum < 16 || maximum < minimum || sample_rate = 0 || bits_per_sample < 4
  then None
  else
    Some
      {
        channels = field 41 3 + 1;
        sample_rate;
        bits_per_sample;
        total_samples = (if total = 0 then None else Some total);
        block_size = (if minimum = maximum then Some minimum else None);
        content;
      }

(* The start of a stream that holds nothing else. *)
let stream_header { content; _ } = marker ^ "\x80\x00\x00\x22" ^ content
