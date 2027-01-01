type damage = [ `None | `Cut | `Damaged ]

type t = {
  info : Metadata.stream_info;
  decoder : Codec.decoder;
  mutable damage : damage;
}

type frame = { offset : int; position : int; samples : float array array }

let create info = { info; decoder = Codec.create_decoder info; damage = `None }
let close { decoder; _ } = Codec.close_decoder decoder

(* Twice what a frame takes when its samples are not compressed. *)
let max_size { info = { channels; bits_per_sample; _ }; _ } block_size =
  (2 * channels * block_size * (bits_per_sample + 1) / 8) + 1024

(* Whether a frame could end in the bytes from [first] on, by its checksum, and the
   checksum so far. *)
let scan window ~first crc =
  let crc = ref crc in
  let ends = ref false in
  Input.peek window (fun bytes start count ->
      for index = start + first to start + count - 1 do
        crc := Frame.crc_16 !crc (Bytes.get_uint8 bytes index);
        if !crc = 0 then ends := true
      done);
  (!crc, !ends)

(* Trying at each read would take a time quadratic in the number of reads, so a frame
   is tried when its checksum says that it can be whole, or when there is so much more
   that it could be damaged. *)
let decode t ~codec window header =
  let limit = max_size t header.Frame.block_size in
  let attempt () =
    let result =
      codec (fun () ->
          Input.peek window (fun bytes first count ->
              Codec.decode t.decoder header bytes first count))
    in
    if result = `Short && Input.available window > limit then `Damaged
    else result
  in
  let rec decode ~scanned ~crc ~tried =
    let held = Input.available window in
    let crc, ends = scan window ~first:scanned crc in
    let wait ~tried =
      if Input.fill window then decode ~scanned:held ~crc ~tried
      else if tried = held then `Short
      else attempt ()
    in
    if ends || held >= 2 * tried then (
      match attempt () with `Short -> wait ~tried:held | result -> result)
    else wait ~tried
  in
  decode ~scanned:0 ~crc:0 ~tried:0

(* A frame is cut short at the end of the input only, so what follows is its own. *)
let note t damage = if t.damage = `None then t.damage <- damage

let take_damage t =
  let damage = t.damage in
  t.damage <- `None;
  damage

let rec next t ~codec window =
  let skip length damage =
    note t damage;
    Input.drop window length;
    next t ~codec window
  in
  let held = Input.available window in
  if held = 0 then if Input.fill window then next t ~codec window else None
  else (
    match Input.index window 0 '\xff' with
      | None -> skip held `Damaged
      | Some junk when junk > 0 -> skip junk `Damaged
      | Some _ -> (
          match
            Frame.parse t.info ~get:(Input.get window)
              ~length:(min held Frame.max_header)
          with
            | `No -> skip 1 `Damaged
            | `Short ->
                if Input.fill window then next t ~codec window else skip 1 `Cut
            | `Header header -> (
                match decode t ~codec window header with
                  | `Damaged -> skip 1 `Damaged
                  | `Short -> skip 1 `Cut
                  | `Frame (samples, size) ->
                      let offset = Input.offset window in
                      Input.drop window size;
                      Some { offset; position = header.position; samples })))
