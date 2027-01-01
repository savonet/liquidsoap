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

(** Ogg encoder: one link per metadata change, over [Ogg.Writer]. *)

open Mm

let log = Log.make ["encoder"; "ogg"]

(** What a codec module makes of its format. *)
type codec = {
  encoder : Ogg.Writer.encoder;
  samplerate : int;
  bytes_per_page : int option;
}

let codecs : (string, Ogg_format.audio -> codec) Hashtbl.t = Hashtbl.create 3

let codec_name = function
  | Ogg_format.Vorbis _ -> "vorbis"
  | Ogg_format.Opus _ -> "opus"
  | Ogg_format.Flac _ -> "flac"

(* The metadata's own [encoder] key gives way to the encoder identification. *)
let comments metadata =
  let valid (key, value) =
    let valid = Ogg.valid_comment (key, value) in
    if not valid then
      log#info "Metadata %S cannot be written as an Ogg comment: dropped" key;
    valid
  in
  let tags =
    List.filter
      (fun (key, _) -> String.lowercase_ascii key <> "encoder")
      (Frame.Metadata.to_list (Frame.Metadata.Export.to_metadata metadata))
  in
  ("ENCODER", Configure.vendor) :: List.filter valid tags

let create_writer ~pos audio =
  try
    let { encoder; samplerate; bytes_per_page } =
      (Hashtbl.find codecs (codec_name audio)) audio
    in
    (Ogg.Writer.create ?page_size:bytes_per_page encoder, samplerate)
  with Ogg.Invalid_configuration reason ->
    Lang_encoder.raise_error ~pos
      (Printf.sprintf "invalid %%%s parameters: %s" (codec_name audio) reason)

(* Puts [bytes] in place of as many at [position], then goes back to the end. *)
let rewrite ~seek ~(sink : Encoder.sink) ~length (position, bytes) =
  seek (Int64.to_int position);
  sink.write (Strings.of_string bytes);
  seek length

let writer audio ({ Encoder.pos; sink; initial_metadata; _ } as creation) =
  let ogg, samplerate = create_writer ~pos audio in
  let channels = Ogg_format.channels audio in
  let converter = Audio_converter.Samplerate.create channels in
  let ratio = float samplerate /. float (Frame.audio_of_seconds 1.) in
  (* The comments of the next link, which the next samples open. An offer that
     no sample follows opens none. *)
  let next_comments = ref (Some (comments initial_metadata)) in
  let link_start = ref None in
  let length = ref 0 in
  let pending_rewrites = ref [] in
  let take { Ogg.Writer.data; link_start = start; rewrite } =
    link_start := start;
    length := !length + String.length data;
    pending_rewrites := Option.to_list rewrite @ !pending_rewrites;
    Strings.of_string data
  in
  let encode frame =
    Option.iter (Ogg.Writer.start_link ogg) !next_comments;
    next_comments := None;
    let samples, offset, length =
      Audio_converter.Samplerate.resample converter ratio (AFrame.pcm frame) 0
        (AFrame.position frame)
    in
    take (Ogg.Writer.encode ogg samples offset length)
  in
  let stop () =
    let tail = Audio_converter.Samplerate.drain converter in
    let last = Ogg.Writer.encode ogg tail 0 (Audio.length tail) in
    let tail_start = last.Ogg.Writer.link_start in
    let last = take last in
    let final = take (Ogg.Writer.finish ogg) in
    link_start := tail_start;
    Strings.append last final
  in
  (* A file can be completed with what is only known at a link's end. *)
  let complete () =
    let rewrites = !pending_rewrites in
    pending_rewrites := [];
    Option.iter
      (fun seek -> List.iter (rewrite ~seek ~sink ~length:!length) rewrites)
      (Encoder.file_seek creation)
  in
  let writer =
    Encoder.writer_of_encoder ~before_end:complete
      {
        Encoder.encode_metadata =
          (fun metadata -> next_comments := Some (comments metadata));
        header = (fun () -> Strings.of_string (Ogg.Writer.header ogg));
        encode;
        stop;
        bitrate = (fun () -> None);
        (* Pages hold whole packets or their continuation: a reader can start at
           any of them. *)
        access_points = None;
        restart_offset = (fun () -> !link_start);
      }
      sink
  in
  {
    writer with
    Encoder.write =
      (fun frame ->
        writer.Encoder.write frame;
        complete ());
    finish =
      (fun how ->
        Fun.protect
          ~finally:(fun () -> Ogg.Writer.close ogg)
          (fun () -> writer.Encoder.finish how));
  }

let () =
  Plug.register Encoder.plug "ogg" ~doc:"ogg encoder." (function
    | Encoder.Ogg { Ogg_format.audio = None } ->
        Some (fun _ -> failwith "%ogg needs an audio stream")
    | Encoder.Ogg { Ogg_format.audio = Some audio }
      when Hashtbl.mem codecs (codec_name audio) ->
        Some (writer audio)
    | _ -> None)
