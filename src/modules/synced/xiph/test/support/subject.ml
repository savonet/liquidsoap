(** The codecs under test behind one interface, native FLAC included. *)

type link = {
  codec : string;
  channels : int;
  rate : int;
  comments : (string * string) list;
  others : string list;
}

type event =
  | Link of link
  | Audio of float array array
  | Gap of int option
  | Skipped of string
  | End

type reader = {
  read : unit -> event;
  position : unit -> float;
  duration : unit -> float option;
  seek : float -> float;
  can_seek : unit -> bool;
  close : unit -> unit;
  counters : Double.t;
}

let decoders = [Vorbis.decoder; Opus.decoder; Flac_ogg.decoder]

let link_of { Ogg.Reader.codec; channels; sample_rate; comments; others; _ } =
  { codec; channels; rate = sample_rate; comments; others }

let open_ogg ?chunk ?seekable ?hook data =
  let counters, input = Double.ogg ?chunk ?seekable ?hook data in
  let reader = Ogg.Reader.create ~decoders input in
  {
    read =
      (fun () ->
        match Ogg.Reader.read reader with
          | Link link -> Link (link_of link)
          | Audio samples -> Audio samples
          | Gap samples -> Gap samples
          | Skipped reason -> Skipped reason
          | End -> End);
    position = (fun () -> Ogg.Reader.position reader);
    duration = (fun () -> Ogg.Reader.duration reader);
    seek = Ogg.Reader.seek reader;
    can_seek = (fun () -> Ogg.Reader.can_seek reader);
    close = (fun () -> Ogg.Reader.close reader);
    counters;
  }

let open_flac ?chunk ?seekable ?hook data =
  let counters, input = Double.flac ?chunk ?seekable ?hook data in
  let decoder = Flac.Decoder.create input in
  let started = ref false in
  {
    read =
      (fun () ->
        if not !started then (
          started := true;
          let { Flac.Decoder.channels; sample_rate; comments; _ } =
            Flac.Decoder.info decoder
          in
          Link
            {
              codec = "native";
              channels;
              rate = sample_rate;
              comments;
              others = [];
            })
        else (
          match Flac.Decoder.read decoder with
            | Audio samples -> Audio samples
            | Gap samples -> Gap samples
            | End -> End));
    position = (fun () -> Flac.Decoder.position decoder);
    duration = (fun () -> Flac.Decoder.duration decoder);
    seek = Flac.Decoder.seek decoder;
    can_seek = (fun () -> Flac.Decoder.can_seek decoder);
    close = (fun () -> Flac.Decoder.close decoder);
    counters;
  }

type writer = {
  encode : float array array -> int -> int -> string;
  finish : unit -> string;
  header : unit -> string;
  close_writer : unit -> unit;
}

type codec = {
  name : string;
  lossless : bool;
  (* One more than what a codec has to hold before it gives something. *)
  frame : int;
  max_channels : int;
  (* Of what is decoded from a stream at 48000 Hz. *)
  tolerance : float;
  create :
    ?page_size:int ->
    ?page_duration:float ->
    ?comments:(string * string) list ->
    channels:int ->
    rate:int ->
    unit ->
    writer;
  open_reader :
    ?chunk:int -> ?seekable:bool -> ?hook:(int -> unit) -> string -> reader;
}

let apply_rewrite data position bytes =
  let data = Bytes.of_string data in
  Bytes.blit_string bytes 0 data position (String.length bytes);
  Bytes.to_string data

let ogg_writer encoder ?comments () =
  let writer = Ogg.Writer.create encoder in
  Option.iter (Ogg.Writer.start_link writer) comments;
  {
    encode =
      (fun samples offset length ->
        (Ogg.Writer.encode writer samples offset length).data);
    finish = (fun () -> (Ogg.Writer.finish writer).data);
    header = (fun () -> Ogg.Writer.header writer);
    close_writer = (fun () -> Ogg.Writer.close writer);
  }

let paged_vorbis ?page_size ?page_duration ~channels ~rate () =
  Vorbis.encoder ?page_size ?page_duration
    { channels; sample_rate = rate; bitrate = Quality 0.5 }

let vorbis_encoder ~channels ~rate = paged_vorbis ~channels ~rate ()

let paged_opus ?page_size ?page_duration ~channels ~rate () =
  Opus.encoder ?page_size ?page_duration
    {
      (Opus.default ~channels ~sample_rate:rate) with
      bitrate = `Bits_per_second (96000 * channels);
    }

let opus_encoder ~channels ~rate = paged_opus ~channels ~rate ()

let flac_encoder ~channels ~rate =
  Flac_ogg.encoder (Flac.default ~channels ~sample_rate:rate)

(* libFLAC has no page settings. *)
let paged_flac ?page_size:_ ?page_duration:_ ~channels ~rate () =
  flac_encoder ~channels ~rate

let in_ogg name
    (encoder :
      ?page_size:int ->
      ?page_duration:float ->
      channels:int ->
      rate:int ->
      unit ->
      Ogg.Writer.encoder) ~lossless ~frame ~max_channels ~tolerance =
  {
    name;
    lossless;
    frame;
    max_channels;
    tolerance;
    create =
      (fun ?page_size ?page_duration ?comments ~channels ~rate () ->
        ogg_writer
          (encoder ?page_size ?page_duration ~channels ~rate ())
          ?comments ());
    open_reader = open_ogg;
  }

let vorbis =
  in_ogg "vorbis" paged_vorbis ~lossless:false ~frame:1024 ~max_channels:8
    ~tolerance:0.

let opus =
  in_ogg "opus" paged_opus ~lossless:false ~frame:960 ~max_channels:2
    ~tolerance:0.1

let flac_ogg =
  in_ogg "flac" paged_flac ~lossless:true ~frame:4096 ~max_channels:8
    ~tolerance:0.

let native =
  {
    name = "native";
    lossless = true;
    frame = 4096;
    max_channels = 8;
    tolerance = 0.;
    create =
      (fun ?page_size:_ ?page_duration:_ ?comments ~channels ~rate () ->
        let encoder =
          Flac.Encoder.create ?comments
            (Flac.default ~channels ~sample_rate:rate)
        in
        {
          encode =
            (fun samples offset length ->
              (Flac.Encoder.encode encoder samples offset length).data);
          finish = (fun () -> (Flac.Encoder.finish encoder).data);
          header = (fun () -> Flac.Encoder.header encoder);
          close_writer = (fun () -> Flac.Encoder.close encoder);
        });
    open_reader = open_flac;
  }

let in_ogg = [vorbis; opus; flac_ogg]
let all = in_ogg @ [native]

(** [cut] gives the length of each successive call. *)
let encode ?page_size ?page_duration ?comments ?cut codec ~rate samples =
  let writer =
    codec.create ?page_size ?page_duration ?comments
      ~channels:(Array.length samples) ~rate ()
  in
  let length = Signal.length samples in
  let output = Buffer.create 65536 in
  let rec encode offset call =
    if offset < length then (
      let count =
        match cut with
          | None -> length
          | Some cut -> min (cut call) (length - offset)
      in
      Buffer.add_string output (writer.encode samples offset count);
      encode (offset + count) (call + 1))
  in
  encode 0 0;
  Buffer.add_string output (writer.finish ());
  writer.close_writer ();
  Buffer.contents output

(** What was read, without the audio: runs of it are counted. *)
type summary =
  [ `Link of string * int * int | `Audio of int | `Gap of int option | `Skipped ]
  list

type played = {
  summary : summary;
  audio : float array array list;
  links : link list;
}

let add_to_summary (summary : summary) event : summary =
  match (event, summary) with
    | Audio samples, `Audio count :: summary ->
        `Audio (count + Signal.length samples) :: summary
    | Audio samples, _ -> `Audio (Signal.length samples) :: summary
    | Link { codec; channels; rate; _ }, _ ->
        `Link (codec, channels, rate) :: summary
    | Gap samples, _ -> `Gap samples :: summary
    | Skipped _, _ -> `Skipped :: summary
    | End, _ -> summary

(** Reads to the end. There is one audio for each link. *)
let play reader =
  let finish parts audio =
    if parts = [] then audio
    else Signal.concat (Array.length (List.hd parts)) (List.rev parts) :: audio
  in
  let rec play summary parts audio links =
    let event = reader.read () in
    let next = add_to_summary summary event in
    match event with
      | End ->
          {
            summary = List.rev summary;
            audio = List.rev (finish parts audio);
            links = List.rev links;
          }
      | Link link -> play next [] (finish parts audio) (link :: links)
      | Audio samples ->
          if Signal.length samples = 0 then Check.fail "an empty audio event";
          play next (samples :: parts) audio links
      | Gap _ | Skipped _ -> play next parts audio links
  in
  play [] [] [] []

let decode ?chunk ?seekable codec data =
  let reader = codec.open_reader ?chunk ?seekable data in
  let played = play reader in
  reader.close ();
  played

let describe (summary : summary) =
  let item = function
    | `Link (codec, channels, rate) ->
        Printf.sprintf "link %s %d %d" codec channels rate
    | `Audio samples -> Printf.sprintf "audio %d" samples
    | `Gap None -> "gap"
    | `Gap (Some samples) -> Printf.sprintf "gap %d" samples
    | `Skipped -> "skipped"
  in
  String.concat ", " (List.map item summary)

let only_audio codec { summary; audio; _ } =
  match (summary, audio) with
    | [`Link _; `Audio _], [audio] -> audio
    | [`Link _], [] -> [||]
    | summary, _ ->
        Check.fail "%s: one link of audio was expected, got %s" codec.name
          (describe summary)

let check_summary ~expected summary fmt =
  Printf.ksprintf
    (fun message ->
      Check.that (expected = summary) "%s: expected [%s], got [%s]" message
        (describe expected) (describe summary))
    fmt
