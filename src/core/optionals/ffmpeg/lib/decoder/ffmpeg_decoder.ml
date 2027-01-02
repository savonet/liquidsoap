(*****************************************************************************

  Liquidsoap, a programmable stream generator.
  Copyright 2003-2026 Savonet team

  This program is free software; you can redistribute it and/or modify
  it under the terms of the GNU General Public License as published by
  the Free Software Foundation; either version 2 of the License, or
  (at your option) any later version.

  This program is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
  GNU General Public License for more details, fully stated in the COPYING
  file at the root of the liquidsoap distribution.

  You should have received a copy of the GNU General Public License
  along with this program; if not, write to the Free Software
  Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301  USA

 *****************************************************************************)

let log = Log.make ["decoder"; "ffmpeg"]

let extension filename =
  try Some (String.lowercase_ascii (Utils.get_ext filename)) with _ -> None

let is_image_extension = Decoder_settings.is_image_extension
let mime_base mime = List.hd (String.split_on_char ';' mime)

let is_image_mime mime =
  List.mem (mime_base mime) Decoder_settings.image_mime_types#get

(* The rejections of each configured stream's decoder, [None] for a stream
   with no decoder in this build. *)
type media_streams = {
  media : string;
  options : Avutil.opts;
  mutable rejections : (string * string) list option list;
}

let configure_stream (type media) ~find ~find_default ~string_of_id
    ~get_params_id ~streams : media Avcodec.params -> media Av.stream_config =
 fun params ->
  let id = get_params_id params in
  let name = string_of_id id in
  let codec =
    match Decoder_settings.preferred_decoder name with
      | None -> None
      | Some decoder ->
          log#info "Trying preferred decoder %s for codec %s" decoder name;
          Some (find decoder)
  in
  let rejections =
    match codec with
      | Some decoder ->
          Some (Avcodec.decoder_option_errors decoder streams.options)
      | None -> (
          match find_default id with
            | decoder ->
                Some (Avcodec.decoder_option_errors decoder streams.options)
            | exception Avutil.Error `Decoder_not_found -> None)
  in
  streams.rejections <- rejections :: streams.rejections;
  let opts =
    if Hashtbl.length streams.options = 0 then None
    else Some (Hashtbl.copy streams.options)
  in
  { Av.codec; opts }

(* decoder.md §4.4: an option is in error when every decoder of its media type
   rejects it; a stream with no decoder cannot tell and is left out. *)
let check_media_options { media; options; rejections } =
  if Hashtbl.length options > 0 then (
    match List.filter_map Fun.id rejections with
      | [] when rejections = [] ->
          log#debug "No %s stream: %s decoder options not applied" media media
      | [] -> ()
      | first :: others ->
          let rejected_everywhere =
            List.filter
              (fun (key, _) ->
                List.for_all (fun stream -> List.mem_assoc key stream) others)
              first
          in
          if rejected_everywhere <> [] then
            Input_options.error
              (Printf.sprintf "Rejected decoder options: %s"
                 (String.concat ", "
                    (List.map
                       (fun (key, reason) ->
                         Printf.sprintf "%s.%s (%s)" media key reason)
                       (List.sort compare rejected_everywhere)))))

type stream_configuration = {
  audio : Avutil.audio Avcodec.params -> Avutil.audio Av.stream_config;
  video : Avutil.video Avcodec.params -> Avutil.video Av.stream_config;
  subtitle : Avutil.subtitle Avcodec.params -> Avutil.subtitle Av.stream_config;
  check_decoder_options : unit -> unit;
}

let stream_configuration ?(decoder = Input_options.no_decoder_options ()) () =
  let streams media options = { media; options; rejections = [] } in
  let audio = streams "audio" decoder.audio in
  let video = streams "video" decoder.video in
  let subtitle = streams "subtitle" decoder.subtitle in
  {
    audio =
      configure_stream ~find:Avcodec.Audio.find_decoder_by_name
        ~find_default:Avcodec.Audio.find_decoder
        ~string_of_id:Avcodec.Audio.string_of_id
        ~get_params_id:Avcodec.Audio.get_params_id ~streams:audio;
    video =
      configure_stream ~find:Avcodec.Video.find_decoder_by_name
        ~find_default:Avcodec.Video.find_decoder
        ~string_of_id:Avcodec.Video.string_of_id
        ~get_params_id:Avcodec.Video.get_params_id ~streams:video;
    subtitle =
      configure_stream ~find:Avcodec.Subtitle.find_decoder_by_name
        ~find_default:Avcodec.Subtitle.find_decoder
        ~string_of_id:Avcodec.Subtitle.string_of_id
        ~get_params_id:Avcodec.Subtitle.get_params_id ~streams:subtitle;
    check_decoder_options =
      (fun () -> List.iter check_media_options [audio; video; subtitle]);
  }

(* Checks an opened container, closing it when a check fails. *)
let checked container checks =
  match List.iter (fun check -> check ()) checks with
    | () -> container
    | exception exn ->
        Av.close container;
        raise exn

let open_file ?(configure = true) ~options filename =
  let { Input_options.format; opts; decoder } = options in
  let check_unused () = Input_options.check_unused options in
  let open_input =
    Opts.with_tls_verify ~log ~hint:(Opts.tls_hint `Options) ~url:filename opts
  in
  if configure then (
    let configuration = stream_configuration ~decoder () in
    let container =
      open_input (fun () ->
          Av.open_input ?format ~opts
            ~configure_audio_stream:configuration.audio
            ~configure_video_stream:configuration.video
            ~configure_subtitle_stream:configuration.subtitle filename)
    in
    checked container [configuration.check_decoder_options; check_unused])
  else
    checked
      (open_input (fun () -> Av.open_input ?format ~opts filename))
      [check_unused]

let file_options ~metadata filename =
  let options = Input_options.of_metadata metadata in
  if is_image_extension filename then Input_options.add_image_options options;
  options

let describe ~options ~url container =
  let description =
    Stream_description.container ?format:options.Input_options.format ~url
      container
  in
  log#important "FFmpeg recognizes %S as %s" url
    (Stream_description.describe description);
  description

let first_video_field ctype =
  List.find_opt
    (fun (field, _) ->
      String.length (Frame.Fields.string_of_field field) >= 5
      && String.sub (Frame.Fields.string_of_field field) 0 5 = "video")
    (Frame.Fields.bindings ctype)

let file_type ~metadata ~ctype filename =
  match first_video_field ctype with
    | Some (_, format)
      when is_image_extension filename && Content.Video.is_format format ->
        Some Frame.Fields.empty
    | _ ->
        let options = file_options ~metadata filename in
        let container = open_file ~options filename in
        Fun.protect
          ~finally:(fun () -> Av.close container)
          (fun () ->
            let description = describe ~options ~url:filename container in
            let decoded = Stream_description.get_type ~ctype description in
            if not (Decode_loop.can_map ~ctype description) then
              failwith "Content type not decodable by this build";
            Some decoded)

let create_file_decoder ~metadata ~ctype filename =
  let options = file_options ~metadata filename in
  let container = open_file ~options filename in
  match
    let description =
      Stream_description.container ?format:options.Input_options.format
        ~url:filename container
    in
    ignore (Stream_description.get_type ~ctype description);
    Decode_loop.create ~request_metadata:metadata ~decode_first_metadata:false
      ~ctype ~description container
  with
    | loop ->
        Decoder.file_decoder ~filename
          ~remaining:(fun () -> Decode_loop.remaining loop)
          ~ctype (Decode_loop.decoder loop)
    | exception exn ->
        Av.close container;
        raise exn

(* The current byte position of a stream input, from the last seek plus every
   byte read since. *)
let stream_io (input : Decoder.input) =
  let position = ref 0 in
  let read buffer offset length =
    let n = input.read buffer offset length in
    position := !position + n;
    n
  in
  let seek =
    Option.map
      (fun lseek offset (whence : Unix.seek_command) ->
        let target =
          match whence with
            | Unix.SEEK_SET -> Some offset
            | Unix.SEEK_CUR -> Some (!position + offset)
            | Unix.SEEK_END -> (
                match input.length with
                  | Some length -> Some (length () + offset)
                  | None -> None)
        in
        match target with
          | None -> -1
          | Some target -> (
              match lseek target with
                | p ->
                    position := p;
                    p
                | exception _ -> -1))
      input.lseek
  in
  (read, seek)

let open_stream ~options ?seek read =
  let { Input_options.format; opts; decoder } = options in
  let configuration = stream_configuration ~decoder () in
  let container =
    Av.open_input_stream ?format ~opts ?seek
      ~configure_audio_stream:configuration.audio
      ~configure_video_stream:configuration.video
      ~configure_subtitle_stream:configuration.subtitle read
  in
  checked container
    [
      configuration.check_decoder_options;
      (fun () -> Input_options.check_unused options);
    ]

let create_stream_decoder ~ctype mime input =
  let options = Input_options.of_mime mime in
  if is_image_mime mime then Input_options.add_image_options options;
  let read, seek = stream_io input in
  let container = open_stream ~options ?seek read in
  try
    let description = describe ~options ~url:mime container in
    ignore (Stream_description.get_type ~ctype description);
    Decode_loop.decoder
      (Decode_loop.create ~decode_first_metadata:true ~ctype ~description
         container)
  with exn ->
    Av.close container;
    raise exn

let duration ~metadata filename =
  let options = Input_options.of_metadata metadata in
  let container = open_file ~configure:false ~options filename in
  Fun.protect
    ~finally:(fun () -> Av.close container)
    (fun () ->
      match Av.get_input_duration ~format:`Millisecond container with
        | Some d -> Int64.to_float d /. 1000.
        | None -> raise Not_found)

let hms_duration value =
  match String.split_on_char ':' value with
    | [h; m; s] -> (
        match
          (int_of_string_opt h, int_of_string_opt m, float_of_string_opt s)
        with
          | Some h, Some m, Some s ->
              Some
                (Printf.sprintf "%g"
                   ((float h *. 3600.) +. (float m *. 60.) +. s))
          | _ -> None)
    | _ -> None

let tags ~metadata filename =
  let options = Input_options.of_metadata metadata in
  let container = open_file ~configure:false ~options filename in
  Fun.protect
    ~finally:(fun () -> Av.close container)
    (fun () ->
      let stream_tags =
        match Av.find_best_audio_stream container with
          | _, stream, _ -> Av.get_metadata stream
          | exception _ -> []
      in
      List.filter_map
        (fun (key, value) ->
          let key = if key = "track" then "tracknumber" else key in
          if String.lowercase_ascii key = "duration" then (
            match (float_of_string_opt value, hms_duration value) with
              | Some _, _ -> Some (key, value)
              | None, Some seconds -> Some (key, seconds)
              | None, None ->
                  log#important "Ignoring invalid duration tag %S" value;
                  None)
          else Some (key, value))
        (stream_tags @ Av.get_input_metadata container))

let metadata_resolver ~metadata ~extension ~mime filename =
  let accepted =
    (match extension with
      | Some ext -> List.mem ext Decoder_settings.file_extensions#get
      | None -> false)
    || List.exists
         (fun m -> mime_base m = mime_base mime)
         Decoder_settings.mime_types#get
  in
  if not accepted then []
  else (
    try tags ~metadata filename
    with exn ->
      log#important "Cannot read the tags of %S: %s" filename
        (Printexc.to_string exn);
      [])

let () =
  Plug.register Decoder.decoders "ffmpeg"
    ~doc:
      "Use FFmpeg to decode any file or stream if its MIME type or file \
       extension is appropriate."
    {
      Decoder.priority = (fun () -> Decoder_settings.priority#get);
      file_extensions =
        (fun () ->
          Some
            (Decoder_settings.file_extensions#get
           @ Decoder_settings.image_file_extensions#get));
      mime_types =
        (fun () ->
          Some
            (Decoder_settings.mime_types#get
           @ Decoder_settings.image_mime_types#get));
      file_type;
      file_decoder = Some create_file_decoder;
      stream_decoder =
        Some (fun ~ctype mime -> Some (create_stream_decoder ~ctype mime));
    };
  Plug.register Request.dresolvers "ffmpeg" ~doc:""
    {
      Request.dpriority = (fun () -> Decoder_settings.priority#get);
      file_extensions = (fun () -> Decoder_settings.file_extensions#get);
      dresolver = duration;
    };
  Plug.register Request.mresolvers "ffmpeg" ~doc:""
    {
      Request.priority = (fun () -> Decoder_settings.metadata_priority#get);
      resolver = metadata_resolver;
    }
