(** Ogg pages read and made without the bindings. *)

type t = {
  offset : int;
  size : int;
  flags : int;
  granulepos : int64;
  serial : int;
  number : int;
  segments : int list;
  body : string;
  checksum_ok : bool;
}

let continued page = page.flags land 1 <> 0
let bos page = page.flags land 2 <> 0
let eos page = page.flags land 4 <> 0

let checksum data =
  let crc = ref 0 in
  String.iter
    (fun c ->
      crc := !crc lxor (Char.code c lsl 24);
      for _ = 1 to 8 do
        crc :=
          if !crc land 0x80000000 <> 0 then
            (!crc lsl 1) lxor 0x04c11db7 land 0xffffffff
          else (!crc lsl 1) land 0xffffffff
      done)
    data;
  !crc

let u32 data at = Int32.to_int (String.get_int32_le data at) land 0xffffffff

let with_checksum data =
  let data = Bytes.of_string data in
  Bytes.set_int32_le data 22 0l;
  Bytes.set_int32_le data 22 (Int32.of_int (checksum (Bytes.to_string data)));
  Bytes.to_string data

exception Not_a_page of int

(** Raises unless the whole string is pages. *)
let walk data =
  let rec walk offset pages =
    if offset = String.length data then List.rev pages
    else (
      match
        let count = String.get_uint8 data (offset + 26) in
        let segments =
          List.init count (fun i -> String.get_uint8 data (offset + 27 + i))
        in
        let body = List.fold_left ( + ) 0 segments in
        let size = 27 + count + body in
        let raw = String.sub data offset size in
        if String.sub raw 0 4 <> "OggS" then raise (Not_a_page offset);
        {
          offset;
          size;
          flags = String.get_uint8 raw 5;
          granulepos = String.get_int64_le raw 6;
          serial = u32 raw 14;
          number = u32 raw 18;
          segments;
          body = String.sub raw (27 + count) body;
          checksum_ok = with_checksum raw = raw;
        }
      with
        | page -> walk (offset + page.size) (page :: pages)
        | exception Invalid_argument _ -> raise (Not_a_page offset))
  in
  walk 0 []

let raw data page = String.sub data page.offset page.size

let packets_ending page =
  List.length (List.filter (fun s -> s < 255) page.segments)

let make ?(flags = 0) ?(granulepos = 0L) ~serial ~number ~segments body =
  let header = Buffer.create 300 in
  Buffer.add_string header "OggS\000";
  Buffer.add_uint8 header flags;
  Buffer.add_int64_le header granulepos;
  Buffer.add_int32_le header (Int32.of_int serial);
  Buffer.add_int32_le header (Int32.of_int number);
  Buffer.add_int32_le header 0l;
  Buffer.add_uint8 header (List.length segments);
  List.iter (Buffer.add_uint8 header) segments;
  Buffer.add_string header body;
  with_checksum (Buffer.contents header)

let segments_of packet =
  let length = String.length packet in
  List.init ((length / 255) + 1) (fun i -> min 255 (length - (255 * i)))

(** One page of whole packets. *)
let of_packets ?flags ?granulepos ~serial ~number packets =
  make ?flags ?granulepos ~serial ~number
    ~segments:(List.concat_map segments_of packets)
    (String.concat "" packets)

(** The page again, with other fields. *)
let remake ?flags ?granulepos ?serial ?number page =
  let default = Option.value in
  make
    ~flags:(default flags ~default:page.flags)
    ~granulepos:(default granulepos ~default:page.granulepos)
    ~serial:(default serial ~default:page.serial)
    ~number:(default number ~default:page.number)
    ~segments:page.segments page.body

(** The packets of one logical stream, in order. *)
let packets pages =
  let partial = Buffer.create 1000 in
  List.concat_map
    (fun page ->
      let position = ref 0 in
      List.filter_map
        (fun size ->
          Buffer.add_substring partial page.body !position size;
          position := !position + size;
          if size = 255 then None
          else (
            let packet = Buffer.contents partial in
            Buffer.clear partial;
            Some packet))
        page.segments)
    pages
