type header = { block_size : int; position : int }

(* Number, block size and sample rate can take 7, 2 and 2 bytes. *)
let max_header = 16

let table width polynomial =
  let top = 1 lsl (width - 1) in
  let mask = (1 lsl width) - 1 in
  Array.init 256 (fun index ->
      let rec shift count crc =
        if count = 0 then crc
        else (
          let next = (crc lsl 1) land mask in
          shift (count - 1)
            (if crc land top <> 0 then next lxor polynomial else next))
      in
      shift 8 (index lsl (width - 8)))

let table_8 = table 8 0x07
let table_16 = table 16 0x8005

let crc_16 crc byte =
  (crc lsl 8) land 0xffff lxor table_16.((crc lsr 8) lxor byte)

exception Short
exception Invalid

let block_size_of_code = function
  | 1 -> `Is 192
  | code when 2 <= code && code <= 5 -> `Is (576 lsl (code - 2))
  | 6 -> `Byte
  | 7 -> `Word
  | code when 8 <= code -> `Is (256 lsl (code - 8))
  | _ -> raise Invalid

let sample_rates =
  [|
    88200; 176400; 192000; 8000; 16000; 22050; 24000; 32000; 44100; 48000; 96000;
  |]

let parse { Metadata.channels; sample_rate; bits_per_sample; block_size; _ }
    ~get ~length =
  let position = ref 0 in
  let crc = ref 0 in
  let next () =
    if !position >= length then raise Short;
    let byte = get !position in
    incr position;
    crc := table_8.(!crc lxor byte);
    byte
  in
  let next_word () =
    let high = next () in
    (high lsl 8) lor next ()
  in
  let check condition = if not condition then raise Invalid in
  (* As UTF-8, extended to 7 bytes. *)
  let read_number ~max_extra =
    let first = next () in
    if first < 0x80 then first
    else (
      let rec ones count =
        if count < 8 && first land (0x80 lsr count) <> 0 then ones (count + 1)
        else count
      in
      let extra = ones 0 - 1 in
      check (1 <= extra && extra <= max_extra);
      let rec read count number =
        if count = 0 then number
        else (
          let byte = next () in
          check (byte land 0xc0 = 0x80);
          read (count - 1) ((number lsl 6) lor (byte land 0x3f)))
      in
      read extra (first land ((1 lsl (6 - extra)) - 1)))
  in
  try
    check (next () = 0xff);
    let second = next () in
    check (second land 0xfe = 0xf8);
    let variable = second land 1 = 1 in
    let sizes = next () in
    let layout = next () in
    check (layout land 1 = 0);
    let assignment = layout lsr 4 in
    check (assignment <= 10);
    check (channels = if assignment < 8 then assignment + 1 else 2);
    let depth = [| bits_per_sample; 8; 12; 0; 16; 20; 24; 32 |] in
    check (bits_per_sample = depth.((layout lsr 1) land 7));
    let size_code = block_size_of_code (sizes lsr 4) in
    let number = read_number ~max_extra:(if variable then 6 else 5) in
    let size =
      match size_code with
        | `Is size -> size
        | `Byte -> next () + 1
        | `Word -> next_word () + 1
    in
    let rate =
      match sizes land 15 with
        | 0 -> sample_rate
        | 12 -> 1000 * next ()
        | 13 -> next_word ()
        | 14 -> 10 * next_word ()
        | 15 -> raise Invalid
        | code -> sample_rates.(code - 1)
    in
    check (rate = sample_rate);
    ignore (next ());
    check (!crc = 0);
    let position =
      if variable then number
      else number * Option.value ~default:size block_size
    in
    `Header { block_size = size; position }
  with
    | Short -> `Short
    | Invalid -> `No

let parse_string info data =
  parse info
    ~get:(fun index -> String.get_uint8 data index)
    ~length:(String.length data)
