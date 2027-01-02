open Ogg.Codec

type config = {
  channels : int;
  sample_rate : int;
  application : [ `Voip | `Audio | `Restricted_lowdelay ];
  bitrate : [ `Auto | `Max | `Bits_per_second of int ];
  vbr : [ `None | `Constrained | `Unconstrained ];
  frame_duration : [ `Ms_2_5 | `Ms_5 | `Ms_10 | `Ms_20 | `Ms_40 | `Ms_60 ];
  complexity : int option;
  max_bandwidth : [ `Narrow | `Medium | `Wide | `Super_wide | `Full ] option;
  signal : [ `Voice | `Music ] option;
  dtx : bool;
  phase_inversion : bool;
}

let default ~channels ~sample_rate =
  {
    channels;
    sample_rate;
    application = `Audio;
    bitrate = `Auto;
    vbr = `Constrained;
    frame_duration = `Ms_20;
    complexity = None;
    max_bandwidth = None;
    signal = None;
    dtx = false;
    phase_inversion = true;
  }

(* Same fields, in the same order, as in opus_stubs.c. The number of a choice is its
   place in the arrays there, and -1 leaves libopus its default. *)
type settings = {
  channels : int;
  sample_rate : int;
  application : int;
  bitrate : int;
  vbr : bool;
  vbr_constraint : bool;
  complexity : int;
  max_bandwidth : int;
  signal : int;
  dtx : bool;
  phase_inversion : bool;
}

type encoder
type decoder

external close_encoder : encoder -> unit = "xiph_opus_close"
external close_decoder : decoder -> unit = "xiph_opus_close"
external version : unit -> string = "xiph_opus_version"
external create_encoder : settings -> encoder = "xiph_opus_encoder"
external lookahead : encoder -> int = "xiph_opus_lookahead"
external encode : encoder -> float array array -> string = "xiph_opus_encode"
external create_decoder : int -> int -> decoder = "xiph_opus_decoder"
external duration : string -> int = "xiph_opus_duration"

external decode : decoder -> string -> float array array option
  = "xiph_opus_decode"

external restart : decoder -> unit = "xiph_opus_restart"

let granule_rate = 48000
let or_default f = Option.fold ~none:(-1) ~some:f

let settings (config : config) =
  {
    channels = config.channels;
    sample_rate = config.sample_rate;
    application =
      (match config.application with
        | `Voip -> 0
        | `Audio -> 1
        | `Restricted_lowdelay -> 2);
    bitrate =
      (match config.bitrate with
        | `Auto -> 0
        | `Max -> -1
        | `Bits_per_second bitrate -> bitrate);
    vbr = config.vbr <> `None;
    vbr_constraint = config.vbr = `Constrained;
    complexity = or_default Fun.id config.complexity;
    max_bandwidth =
      or_default
        (function
          | `Narrow -> 0
          | `Medium -> 1
          | `Wide -> 2
          | `Super_wide -> 3
          | `Full -> 4)
        config.max_bandwidth;
    signal = or_default (function `Voice -> 0 | `Music -> 1) config.signal;
    dtx = config.dtx;
    phase_inversion = config.phase_inversion;
  }

let frame_size ({ frame_duration; sample_rate; _ } : config) =
  let tenths_of_ms =
    match frame_duration with
      | `Ms_2_5 -> 25
      | `Ms_5 -> 50
      | `Ms_10 -> 100
      | `Ms_20 -> 200
      | `Ms_40 -> 400
      | `Ms_60 -> 600
  in
  sample_rate * tenths_of_ms / 10000

let check (config : config) =
  Contract.check_range "channels" config.channels 1 2;
  if not (List.mem config.sample_rate [8000; 12000; 16000; 24000; 48000]) then
    raise
      (Ogg.Invalid_configuration
         (Printf.sprintf
            "sample_rate is %d, not one of 8000, 12000, 16000, 24000, 48000"
            config.sample_rate));
  (match config.bitrate with
    | `Bits_per_second bitrate ->
        Contract.check_range "bitrate" bitrate 500 512000
    | `Auto | `Max -> ());
  Option.iter
    (fun complexity -> Contract.check_range "complexity" complexity 0 10)
    config.complexity

let create settings =
  try create_encoder settings
  with Failure reason -> raise (Ogg.Invalid_configuration reason)

let head_magic = "OpusHead"
let tags_magic = "OpusTags"

let serialize_head ({ channels; sample_rate; _ } : config) ~pre_skip =
  let head = Buffer.create 19 in
  Buffer.add_string head head_magic;
  Buffer.add_uint8 head 1;
  Buffer.add_uint8 head channels;
  Buffer.add_uint16_le head pre_skip;
  Buffer.add_int32_le head (Int32.of_int sample_rate);
  Buffer.add_int16_le head 0;
  Buffer.add_uint8 head 0;
  Buffer.contents head

let start_encoder (config : config) settings pages ~serial comments =
  let encoder = create settings in
  let frame_size = frame_size config in
  let scale = granule_rate / config.sample_rate in
  let lookahead = lookahead encoder in
  let pager = Pager.create ~serial ~granule_rate pages in
  Pager.add_headers pager
    [
      serialize_head config ~pre_skip:(lookahead * scale);
      tags_magic ^ Comments.serialize ~vendor:(version ()) comments;
    ];
  let header = Pager.take pager in
  let chunks = Chunks.create ~channels:config.channels frame_size in
  let frames = ref 0 in
  let submit ?last samples =
    incr frames;
    let position = Option.value ~default:(!frames * frame_size) last * scale in
    Pager.add pager
      {
        Page.data = encode encoder samples;
        granulepos = Int64.of_int position;
        bos = false;
        eos = last <> None;
      }
  in
  let encode samples offset length =
    Chunks.add chunks samples offset length submit;
    Pager.take pager
  in
  let finish () =
    let stop = (!frames * frame_size) + Chunks.filled chunks + lookahead in
    let rec flush () =
      Chunks.pad chunks;
      if (!frames + 1) * frame_size >= stop then
        submit ~last:stop (Chunks.data chunks)
      else (
        submit (Chunks.data chunks);
        flush ())
    in
    flush ();
    (Pager.take pager, None)
  in
  ( header,
    { Ogg.Writer.encode; finish; close = (fun () -> close_encoder encoder) } )

let encoder ?page_size ?page_duration (config : config) =
  check config;
  let settings = settings config in
  close_encoder (create settings);
  let pages = Pager.parameters ?page_size ?page_duration () in
  {
    Ogg.Writer.channels = config.channels;
    start = start_encoder config settings pages;
  }

type head = { channels : int; pre_skip : int; gain : int }

let recognize = String.starts_with ~prefix:head_magic

let parse_head packet =
  if String.length packet < 19 || not (recognize packet) then
    Error "bad Opus header"
  else (
    let version = String.get_uint8 packet 8 in
    let channels = String.get_uint8 packet 9 in
    let family = String.get_uint8 packet 18 in
    if version > 15 then
      Error (Printf.sprintf "version %d of Opus in Ogg" version)
    else if family <> 0 then
      Error (Printf.sprintf "Opus channel mapping family %d" family)
    else if channels <> 1 && channels <> 2 then
      Error (Printf.sprintf "Opus with %d channels" channels)
    else
      Ok
        {
          channels;
          pre_skip = String.get_uint16_le packet 10;
          gain = String.get_int16_le packet 16;
        })

let create_instance () =
  let head = ref None in
  let decoder = ref None in
  let header packet =
    match !head with
      | None -> (
          match parse_head packet with
            | Error reason -> `Refused reason
            | Ok parsed ->
                head := Some parsed;
                `More)
      | Some { channels; pre_skip; gain } ->
          if not (String.starts_with ~prefix:tags_magic packet) then
            `Refused "no Opus comment header"
          else (
            let vendor, comments =
              Comments.parse packet (String.length tags_magic)
            in
            decoder := Some (create_decoder channels gain);
            `Ready
              {
                Decoder.channels;
                sample_rate = granule_rate;
                vendor;
                comments;
                pre_skip;
                pre_roll = 3840;
                drop_early = false;
              })
  in
  let duration ~previous:_ packet =
    let samples = duration packet in
    if samples > 0 then Some samples else None
  in
  {
    Decoder.header;
    duration;
    decode = (fun packet -> Option.bind !decoder (fun d -> decode d packet));
    restart = (fun () -> Option.iter restart !decoder);
    close = (fun () -> Option.iter close_decoder !decoder);
  }

let decoder = { Decoder.name = "opus"; recognize; create = create_instance }
