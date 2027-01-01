open Ogg.Codec

type bitrate =
  | Quality of float
  | Managed of {
      nominal : int option;
      minimum : int option;
      maximum : int option;
    }

type config = { channels : int; sample_rate : int; bitrate : bitrate }
type state

external close : state -> unit = "xiph_vorbis_close"

external create_encoder :
  int -> int -> float -> int -> int -> int -> state option
  = "xiph_vorbis_encoder_bytecode" "xiph_vorbis_encoder"

external start : state -> string array -> string array = "xiph_vorbis_start"

type packet = { data : string; granulepos : int64; eos : bool }

external encode : state -> float array array -> int -> packet array
  = "xiph_vorbis_encode"

external is_header : string -> bool = "xiph_vorbis_is_header"
external create_decoder : unit -> state = "xiph_vorbis_decoder"
external header : state -> string -> bool = "xiph_vorbis_header"
external format : state -> int * int * int = "xiph_vorbis_format"
external block_size : state -> string -> int = "xiph_vorbis_block_size"

external decode : state -> string -> float array array option
  = "xiph_vorbis_decode"

external restart : state -> unit = "xiph_vorbis_restart"

let invalid reason = raise (Ogg.Invalid_configuration reason)

(* libvorbis takes its rates as [long], of 32 bits on some systems. *)
let max_rate = 0x7fffffff

let check_bitrate = function
  | Quality quality ->
      if not (-0.1 <= quality && quality <= 1.) then
        invalid (Printf.sprintf "quality is %g, out of -0.1 to 1" quality)
  | Managed { nominal; minimum; maximum } ->
      let given = List.filter_map Fun.id [minimum; nominal; maximum] in
      if given = [] then invalid "no bit rate given";
      List.iter
        (fun rate -> Contract.check_range "bit rate" rate 1 max_rate)
        given;
      if List.sort compare given <> given then
        invalid "bit rates are not in order"

let create { channels; sample_rate; bitrate } =
  let encoder =
    match bitrate with
      | Quality quality -> create_encoder channels sample_rate quality 0 0 0
      | Managed { nominal; minimum; maximum } ->
          let rate = Option.value ~default:0 in
          create_encoder channels sample_rate 0. (rate maximum) (rate nominal)
            (rate minimum)
  in
  match encoder with
    | Some encoder -> encoder
    | None ->
        invalid
          "libvorbis has no mode for this sample rate, channels and bit rate"

(* libvorbis extrapolates from what it is first given, and decides on its blocks as
   input comes: only chunks of one size make its output independent of the cuts. *)
let chunk_size = 1024

let encoder ?page_size ?page_duration config =
  let { channels; sample_rate; bitrate } = config in
  Contract.check_range "channels" channels 1 8;
  Contract.check_range "sample_rate" sample_rate 1 max_rate;
  check_bitrate bitrate;
  close (create config);
  let pages = Pager.parameters ?page_size ?page_duration () in
  let start ~serial comments =
    let encoder = create config in
    let pager = Pager.create ~serial ~granule_rate:sample_rate pages in
    Pager.add_headers pager
      (Array.to_list
         (start encoder (Array.of_list (Comments.entries comments))));
    let header = Pager.take pager in
    let chunks = Chunks.create ~channels chunk_size in
    let submit samples length =
      Array.iter
        (fun { data; granulepos; eos } ->
          Pager.add pager { Page.data; granulepos; bos = false; eos })
        (encode encoder samples length)
    in
    let encode samples offset length =
      Chunks.add chunks samples offset length (fun samples ->
          submit samples chunk_size);
      Pager.take pager
    in
    let finish () =
      if Chunks.filled chunks > 0 then
        submit (Chunks.data chunks) (Chunks.filled chunks);
      submit [||] 0;
      (Pager.take pager, None)
    in
    (header, { Ogg.Writer.encode; finish; close = (fun () -> close encoder) })
  in
  { Ogg.Writer.channels; start }

let comment_header = "\x03vorbis"
let no_comments = comment_header ^ Comments.serialize ~vendor:"" [] ^ "\x01"

let create_instance () =
  let decoder = create_decoder () in
  let read = ref `Nothing in
  let accept name packet state result =
    if header decoder packet then (
      read := state;
      result ())
    else `Refused (Printf.sprintf "bad Vorbis %s header" name)
  in
  let more () = `More in
  let header packet =
    match !read with
      | `Nothing when is_header packet ->
          accept "identification" packet `Identification more
      | `Identification when String.starts_with ~prefix:comment_header packet ->
          let comments = Comments.parse packet (String.length comment_header) in
          accept "comment" no_comments (`Comments comments) more
      | `Comments (vendor, comments) ->
          accept "setup" packet `Setup (fun () ->
              let channels, sample_rate, pre_roll = format decoder in
              `Ready
                {
                  Decoder.channels;
                  sample_rate;
                  vendor;
                  comments;
                  pre_skip = 0;
                  pre_roll;
                  drop_early = true;
                })
      | `Nothing | `Identification | `Setup ->
          `Refused "Vorbis headers out of order"
  in
  let block_size packet =
    let size = block_size decoder packet in
    if size > 0 then Some size else None
  in
  let duration ~previous packet =
    Option.map
      (fun size ->
        match Option.bind previous block_size with
          | None -> 0
          | Some previous -> (previous + size) / 4)
      (block_size packet)
  in
  {
    Decoder.header;
    duration;
    decode = decode decoder;
    restart = (fun () -> restart decoder);
    close = (fun () -> close decoder);
  }

let decoder =
  { Decoder.name = "vorbis"; recognize = is_header; create = create_instance }
