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

(** OGG encoder *)

open Mm

type track = {
  encode : Ogg_muxer.t -> nativeint -> Frame.t -> unit;
  reset : Ogg_muxer.t -> Frame.Metadata.Export.t -> nativeint;
  drain : Ogg_muxer.t -> nativeint -> unit;
      (** Encodes what the track still holds, before its stream ends. *)
  mutable id : nativeint option;
}

(* The comments of a link: the metadata without an [encoder] key of its own,
   which the encoder identification replaces. *)
let tags metadata =
  List.filter
    (fun (key, _) -> String.lowercase_ascii key <> "encoder")
    (Frame.Metadata.to_list (Frame.Metadata.Export.to_metadata metadata))

let comments metadata = ("ENCODER", Configure.vendor) :: tags metadata
let audio_encoders = Hashtbl.create 3
let theora_encoder = ref None

(** Helper to encode audio *)
let encode_audio ~channels ~src_freq ~dst_freq () =
  let samplerate_converter = Audio_converter.Samplerate.create channels in
  (* start and len are in main ticks. *)
  let encode encoder id frame =
    let b = AFrame.pcm frame in
    let len = AFrame.position frame in
    let buf, start, len =
      Audio_converter.Samplerate.resample samplerate_converter
        (dst_freq /. src_freq) b 0 len
    in
    let data =
      Ogg_muxer.Audio_data
        { Ogg_muxer.data = buf; offset = start; length = len }
    in
    Ogg_muxer.encode encoder id data
  in
  let drain encoder id =
    let buf = Audio_converter.Samplerate.drain samplerate_converter in
    let length = Audio.length buf in
    if 0 < length then
      Ogg_muxer.encode encoder id
        (Ogg_muxer.Audio_data { Ogg_muxer.data = buf; offset = 0; length })
  in
  (encode, drain)

(** Helper to encode video. *)
let encode_video encoder id frame =
  let content = Frame.get frame Frame.Fields.video in
  let buf = Content.Video.get_data content in
  let data =
    List.map
      (fun (_, img) -> Video.Canvas.Image.render img)
      buf.Content.Video.data
  in
  match data with
    | [] -> ()
    | data ->
        let length = List.length data in
        let data =
          Ogg_muxer.Video_data
            { Ogg_muxer.data = Array.of_list data; offset = 0; length }
        in
        Ogg_muxer.encode encoder id data

let encoder_name = function
  | Ogg_format.Vorbis _ -> "vorbis"
  | Ogg_format.Opus _ -> "opus"
  | Ogg_format.Flac _ -> "flac"
  | Ogg_format.Speex _ -> "speex"

let prepare_encoder ~pos name =
  if not (Hashtbl.mem audio_encoders name) then
    Lang_encoder.raise_error ~pos
      (Printf.sprintf "Could not find any %s encoder." name);
  fun () -> Hashtbl.find audio_encoders name

let encoder ~pos { Ogg_format.audio; video } =
  let get_audio_encoder =
    Option.map (fun p -> (p, prepare_encoder ~pos (encoder_name p))) audio
  in
  let get_video_encoder =
    Option.map
      (fun p ->
        let enc = Option.get !theora_encoder in
        (p, enc))
      video
  in
  fun name meta ->
    let tracks = [] in
    let tracks =
      match get_audio_encoder with
        | Some (params, enc) -> enc () params :: tracks
        | None -> tracks
    in
    let tracks =
      match get_video_encoder with
        | Some (params, enc) -> enc params :: tracks
        | None -> tracks
    in
    let ogg_enc = Ogg_muxer.create name in
    let rec enc =
      {
        Encoder.encode_metadata;
        encode;
        header = (fun () -> Ogg_muxer.get_header ogg_enc);
        stop;
        bitrate = (fun () -> None);
        (* Pages hold whole audio packets or their continuation: a reader can
           start at any of them. With video, a reader starts at a key frame. *)
        access_points =
          (if video = None then None
           else Some (fun () -> Ogg_muxer.last_access_points ogg_enc));
        restart_offset = (fun () -> Ogg_muxer.last_link_start ogg_enc);
      }
    and streams_start () =
      let f track =
        match track.id with
          | Some _ -> ()
          | None -> track.id <- Some (track.reset ogg_enc meta)
      in
      List.iter f tracks;
      Ogg_muxer.streams_start ogg_enc
    and encode frame =
      (* We do a lazy start, to
       * avoid empty streams at beginning.. *)
      if Ogg_muxer.state ogg_enc <> Ogg_muxer.Streaming then streams_start ();
      let f track = track.encode ogg_enc (Option.get track.id) frame in
      List.iter f tracks;
      Ogg_muxer.get_data ogg_enc
    (* The rate converter is drained only at the stream's end: across links it
       keeps its history, so a new link does not start on a cold filter. *)
    and ogg_stop ~drain =
      let f track =
        if drain then Option.iter (track.drain ogg_enc) track.id;
        track.id <- None
      in
      List.iter f tracks;
      Ogg_muxer.end_of_stream ogg_enc
    and stop () =
      ogg_stop ~drain:true;
      Ogg_muxer.get_data ogg_enc
    and encode_metadata m =
      ogg_stop ~drain:false;
      let f track = track.id <- Some (track.reset ogg_enc m) in
      List.iter f tracks
    in
    enc

let () =
  Plug.register Encoder.plug "ogg" ~doc:"ogg encoder." (function
    | Encoder.Ogg ({ Ogg_format.audio; video } as m)
      when Option.fold ~none:true
             ~some:(fun audio ->
               Hashtbl.mem audio_encoders (encoder_name audio))
             audio
           && (video = None || !theora_encoder <> None) ->
        Some
          (fun { Encoder.pos; name; sink; initial_metadata; _ } ->
            Encoder.writer_of_encoder
              (encoder ~pos m name initial_metadata)
              sink)
    | _ -> None)
