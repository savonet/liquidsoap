type packet = { data : string; granulepos : int64; bos : bool; eos : bool }

type t = {
  offset : int;
  continued : bool;
  bos : bool;
  eos : bool;
  granulepos : int64;
  serial : int;
  number : int;
  segments : string;
  body : string;
}

external set_checksum : bytes -> int -> int -> int -> unit
  = "xiph_ogg_set_checksum"
[@@noalloc]

let max_size = 65307
let fixed_header = 27
let capture = "OggS"
let flag_continued = 1
let flag_bos = 2
let flag_eos = 4
let u32 value = Int32.to_int value land 0xffffffff

let body_length segments =
  String.fold_left (fun sum size -> sum + Char.code size) 0 segments

let build ~continued ~bos ~eos ~granulepos ~serial ~number ~segments body =
  let header = fixed_header + String.length segments in
  let page = Bytes.create (header + String.length body) in
  let flag value set = if set then value else 0 in
  Bytes.blit_string capture 0 page 0 4;
  Bytes.set_uint8 page 4 0;
  Bytes.set_uint8 page 5
    (flag flag_continued continued lor flag flag_bos bos lor flag flag_eos eos);
  Bytes.set_int64_le page 6 granulepos;
  Bytes.set_int32_le page 14 (Int32.of_int serial);
  Bytes.set_int32_le page 18 (Int32.of_int number);
  Bytes.set_uint8 page 26 (String.length segments);
  Bytes.blit_string segments 0 page fixed_header (String.length segments);
  Bytes.blit_string body 0 page header (String.length body);
  set_checksum page 0 header (String.length body);
  Bytes.unsafe_to_string page

let parse ~offset data =
  let flags = String.get_uint8 data 5 in
  let count = String.get_uint8 data 26 in
  let header = fixed_header + count in
  {
    offset;
    continued = flags land flag_continued <> 0;
    bos = flags land flag_bos <> 0;
    eos = flags land flag_eos <> 0;
    granulepos = String.get_int64_le data 6;
    serial = u32 (String.get_int32_le data 14);
    number = u32 (String.get_int32_le data 18);
    segments = String.sub data fixed_header count;
    body = String.sub data header (String.length data - header);
  }

let has_valid_checksum data =
  let header = fixed_header + String.get_uint8 data 26 in
  let copy = Bytes.of_string data in
  set_checksum copy 0 header (String.length data - header);
  Bytes.get_int32_le copy 22 = String.get_int32_le data 22

(* A segment shorter than 255 bytes ends a packet. *)
let ends_packet page = String.exists (fun size -> size <> '\255') page.segments

let known_granule page =
  if
    Int64.compare page.granulepos 0L < 0
    || Int64.compare page.granulepos (Int64.shift_left 1L 61) >= 0
  then None
  else Some (Int64.to_int page.granulepos)

let size { segments; body; _ } =
  fixed_header + String.length segments + String.length body

let size_at data offset =
  let count = String.get_uint8 data (offset + 26) in
  fixed_header + count
  + body_length (String.sub data (offset + fixed_header) count)

let whole_pages data =
  let length = String.length data in
  let rec count offset =
    if
      offset + fixed_header > length
      || offset + fixed_header + String.get_uint8 data (offset + 26) > length
    then offset
    else (
      let next = offset + size_at data offset in
      if next > length then offset else count next)
  in
  count 0
