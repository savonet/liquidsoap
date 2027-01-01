open Flac.Internal
module Decoder = Ogg.Codec.Decoder
module Page = Ogg.Codec.Page

let magic = "\x7fFLAC\x01"
let marker_position = 9
let block_position = marker_position + String.length Metadata.marker
let content_position = block_position + Metadata.header_length
let first_packet_length = content_position + Metadata.stream_info_length

(* The complete STREAMINFO block in the page that holds the first packet. *)
let complete_first_page page stream_info =
  let {
    Page.continued;
    bos;
    eos;
    granulepos;
    serial;
    number;
    segments;
    body;
    _;
  } =
    Page.parse ~offset:0 page
  in
  let body = Bytes.of_string body in
  Bytes.blit_string stream_info 0 body content_position
    (String.length stream_info);
  Page.build ~continued ~bos ~eos ~granulepos ~serial ~number ~segments
    (Bytes.unsafe_to_string body)

let create_encoder ?serial ~comments ?picture config =
  try Codec.create_encoder ?serial ~comments ?picture config
  with Flac.Invalid_configuration reason ->
    raise (Ogg.Invalid_configuration reason)

(* libFLAC writes a page in several pieces, which are not promised to end with a
   call. *)
let whole_pages encoder =
  let rest = ref "" in
  fun () ->
    let data = !rest ^ Codec.take_output encoder in
    let length = Page.whole_pages data in
    rest := String.sub data length (String.length data - length);
    String.sub data 0 length

let encoder ?picture config =
  Codec.close_encoder (create_encoder ~serial:0 ~comments:[] ?picture config);
  let start ~serial _ comments =
    let encoder = create_encoder ~serial ~comments ?picture config in
    let take_pages = whole_pages encoder in
    let header = take_pages () in
    let encode samples offset length =
      Codec.encode encoder samples offset length;
      take_pages ()
    in
    let finish () =
      let stream_info = Codec.finish encoder in
      let first_page = String.sub header 0 (Page.size_at header 0) in
      (take_pages (), Some (0, complete_first_page first_page stream_info))
    in
    ( header,
      {
        Ogg.Writer.encode;
        finish;
        close = (fun () -> Codec.close_encoder encoder);
      } )
  in
  { Ogg.Writer.channels = config.Flac.channels; start }

let recognize packet =
  String.length packet >= first_packet_length
  && String.starts_with ~prefix:magic packet
  && String.sub packet marker_position (String.length Metadata.marker)
     = Metadata.marker
  &&
    match Metadata.parse_header packet block_position with
    | `Stream_info, _, length -> length = Metadata.stream_info_length
    | _ -> false

type stream = {
  info : Metadata.stream_info;
  decoder : Codec.decoder;
  mutable comments : (string * (string * string) list) option;
}

let format { info = { channels; sample_rate; _ }; comments; _ } =
  let vendor, comments = Option.value ~default:("", []) comments in
  {
    Decoder.channels;
    sample_rate;
    vendor;
    comments;
    pre_skip = 0;
    pre_roll = 0;
    drop_early = false;
  }

let create_instance () =
  let stream = ref None in
  let read_first packet =
    if not (recognize packet) then `Refused "bad FLAC header"
    else (
      match Metadata.parse_stream_info packet content_position with
        | None -> `Refused "bad FLAC STREAMINFO block"
        | Some info ->
            let started =
              { info; decoder = Codec.create_decoder info; comments = None }
            in
            stream := Some started;
            let _, last, _ = Metadata.parse_header packet block_position in
            if last then `Ready (format started) else `More)
  in
  let read_block stream packet =
    if String.starts_with ~prefix:"\xff" packet then
      `Ready_before (format stream)
    else if String.length packet < Metadata.header_length then
      `Refused "bad FLAC metadata block"
    else (
      let kind, last, _ = Metadata.parse_header packet 0 in
      if kind = `Comments && stream.comments = None then
        stream.comments <-
          Some (Ogg.Codec.Comments.parse packet Metadata.header_length);
      if last then `Ready (format stream) else `More)
  in
  let header packet =
    match !stream with
      | None -> read_first packet
      | Some stream -> read_block stream packet
  in
  let frame_header packet =
    Option.bind !stream (fun { info; decoder; _ } ->
        match Frame.parse_string info packet with
          | `Header header -> Some (decoder, header)
          | `No | `Short -> None)
  in
  let duration ~previous:_ packet =
    Option.map
      (fun (_, { Frame.block_size; _ }) -> block_size)
      (frame_header packet)
  in
  let decode packet =
    Option.bind (frame_header packet) (fun (decoder, header) ->
        let length = String.length packet in
        match
          Codec.decode decoder header (Bytes.unsafe_of_string packet) 0 length
        with
          | `Frame (samples, size) when size = length -> Some samples
          | `Frame _ | `Short | `Damaged -> None)
  in
  {
    Decoder.header;
    duration;
    decode;
    restart = ignore;
    close =
      (fun () ->
        Option.iter (fun { decoder; _ } -> Codec.close_decoder decoder) !stream);
  }

let decoder = { Decoder.name = "flac"; recognize; create = create_instance }
