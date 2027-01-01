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

open Mm

(** FLAC encoder *)

let log = Log.make ["encoder"; "flac"]

(* The comments: the encoder identification on every sink, the tags on a file
   only. *)
let comments ~tags metadata =
  let legal (key, value) =
    let legal = Flac.valid_comment (key, value) in
    if not legal then
      log#important "Metadata %S cannot be written as a FLAC comment: dropped"
        key;
    legal
  in
  let cover_keys = Metadata_settings.conf_meta_cover#get in
  let tags =
    if tags then
      List.filter
        (fun (key, _) ->
          let key = String.lowercase_ascii key in
          key <> "encoder" && not (List.mem key cover_keys))
        metadata
    else []
  in
  ("ENCODER", Configure.vendor) :: List.filter legal tags

let writer flac ({ Encoder.sink; initial_metadata; _ } as creation) =
  let metadata =
    Frame.Metadata.to_list (Frame.Metadata.Export.to_metadata initial_metadata)
  in
  (* The file form: tags, a cover, and a STREAMINFO block completed at the
     end. *)
  let file_seek = Encoder.file_seek creation in
  let file_form = file_seek <> None in
  let picture =
    if file_form then
      Option.map
        (fun { Utils.mime_type; picture } -> { Flac.mime_type; data = picture })
        (Utils.cover_of_metadata metadata)
    else None
  in
  let channels = flac.Flac_format.channels in
  let samplerate_converter = Audio_converter.Samplerate.create channels in
  let samplerate = Deferred.force flac.Flac_format.samplerate in
  let src_freq = float (Frame.audio_of_seconds 1.) in
  let dst_freq = float samplerate in
  let enc =
    Flac.Encoder.create
      ~comments:(comments ~tags:file_form metadata)
      ?picture
      {
        Flac.channels;
        sample_rate = samplerate;
        bits_per_sample = flac.Flac_format.bits_per_sample;
        compression = flac.Flac_format.compression;
      }
  in
  let pending_rewrite = ref None in
  let take { Flac.Encoder.data; rewrite } =
    if rewrite <> None then pending_rewrite := rewrite;
    Strings.of_string data
  in
  let encode frame =
    let samples, offset, length =
      Audio_converter.Samplerate.resample samplerate_converter
        (dst_freq /. src_freq) (AFrame.pcm frame) 0 (AFrame.position frame)
    in
    take (Flac.Encoder.encode enc samples offset length)
  in
  let stop () =
    let tail = Audio_converter.Samplerate.drain samplerate_converter in
    let last = take (Flac.Encoder.encode enc tail 0 (Audio.length tail)) in
    Strings.append last (take (Flac.Encoder.finish enc))
  in
  (* A file's STREAMINFO block is completed once its length is known. *)
  let complete () =
    match (file_seek, !pending_rewrite) with
      | Some seek, Some (position, bytes) ->
          seek position;
          sink.Encoder.write (Strings.of_string bytes)
      | _ -> ()
  in
  (* The library hands over whole frames: a call's output starts on one. *)
  let writer =
    Encoder.writer_of_encoder ~before_end:complete
      {
        Encoder.encode_metadata = (fun _ -> ());
        header = (fun () -> Strings.of_string (Flac.Encoder.header enc));
        encode;
        stop;
        bitrate = (fun () -> None);
        access_points = None;
        restart_offset = (fun () -> None);
      }
      sink
  in
  {
    writer with
    Encoder.finish =
      (fun how ->
        Fun.protect
          ~finally:(fun () -> Flac.Encoder.close enc)
          (fun () -> writer.Encoder.finish how));
  }

let () =
  Plug.register Encoder.plug "flac" ~doc:"Flac encoder." (function
    | Encoder.Flac m -> Some (writer m)
    | _ -> None)
