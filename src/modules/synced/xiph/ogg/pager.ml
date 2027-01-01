type parameters = { page_size : int; page_duration : float }

let parameters ?(page_size = 4096) ?(page_duration = 1.) () =
  Contract.check_range "page_size" page_size 1 65025;
  if not (page_duration > 0.) then
    raise (Contract.Invalid_configuration "page_duration is not over 0");
  { page_size; page_duration }

type t = {
  serial : int;
  page_size : int;
  max_duration : int64;
  output : Buffer.t;
  segments : Buffer.t;
  body : Buffer.t;
  mutable number : int;
  mutable continued : bool;
  mutable granulepos : int64;
  mutable last_end : int64;
  mutable no_packet_end : int64;
}

let create ~serial ~granule_rate { page_size; page_duration } =
  let duration = page_duration *. float granule_rate in
  {
    serial;
    page_size;
    max_duration =
      (if duration >= 1e18 then Int64.max_int
       else Int64.max 1L (Int64.of_float duration));
    output = Buffer.create 8192;
    segments = Buffer.create 255;
    body = Buffer.create 8192;
    number = 0;
    continued = false;
    granulepos = 0L;
    last_end = 0L;
    no_packet_end = 0L;
  }

let close_page t ~eos ~continues =
  if Buffer.length t.segments > 0 then (
    Buffer.add_string t.output
      (Page.build ~continued:t.continued ~bos:(t.number = 0) ~eos
         ~granulepos:t.granulepos ~serial:t.serial ~number:t.number
         ~segments:(Buffer.contents t.segments)
         (Buffer.contents t.body));
    Buffer.clear t.segments;
    Buffer.clear t.body;
    if t.granulepos >= 0L then t.last_end <- t.granulepos;
    t.granulepos <- t.no_packet_end;
    t.continued <- continues;
    t.number <- t.number + 1)

let lasts_over t granulepos =
  Int64.compare (Int64.sub granulepos t.last_end) t.max_duration

let add_packet ~flush t ({ data; granulepos; eos; _ } : Page.packet) =
  if lasts_over t granulepos > 0 then close_page t ~eos:false ~continues:false;
  let length = String.length data in
  let segments = (length / 255) + 1 in
  for segment = 0 to segments - 1 do
    let position = segment * 255 in
    let size = min 255 (length - position) in
    let last = segment = segments - 1 in
    Buffer.add_uint8 t.segments size;
    Buffer.add_substring t.body data position size;
    if last then t.granulepos <- granulepos;
    if
      Buffer.length t.body >= t.page_size
      || Buffer.length t.segments = 255
      || (last && (flush || eos || lasts_over t granulepos >= 0))
    then close_page t ~eos:(last && eos) ~continues:(not last)
  done

let add t packet = add_packet ~flush:false t packet

let add_headers t headers =
  let last = List.length headers - 1 in
  List.iteri
    (fun index data ->
      add_packet
        ~flush:(index = 0 || index = last)
        t
        { Page.data; granulepos = 0L; bos = index = 0; eos = false })
    headers;
  t.no_packet_end <- -1L;
  t.granulepos <- -1L

let take t =
  let output = Buffer.contents t.output in
  Buffer.clear t.output;
  output
