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
    let legal =
      Flac.Encoder.vorbiscomment_entry_name_is_legal key
      && Flac.Encoder.vorbiscomment_entry_value_is_legal value
    in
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

(* A FLAC block holds less than 16 MiB: the picture, its MIME type and 32 bytes
   of description. *)
let picture metadata =
  match Utils.cover_of_metadata metadata with
    | None -> None
    | Some { Utils.mime_type; picture }
      when String.length picture + String.length mime_type + 32 < 1 lsl 24 ->
        Some { Flac.Encoder.mime_type; picture }
    | Some _ ->
        log#important "The cover is too large for a FLAC file: dropped";
        None

let writer flac ({ Encoder.sink; initial_metadata; _ } as creation) =
  let metadata =
    Frame.Metadata.to_list (Frame.Metadata.Export.to_metadata initial_metadata)
  in
  (* The file form: tags, a cover, and a STREAMINFO block completed at the
     end. *)
  let file_seek = Encoder.file_seek creation in
  let file_form = file_seek <> None in
  let picture = if file_form then picture metadata else None in
  let channels = flac.Flac_format.channels in
  let samplerate_converter = Audio_converter.Samplerate.create channels in
  let samplerate = Deferred.force flac.Flac_format.samplerate in
  let src_freq = float (Frame.audio_of_seconds 1.) in
  let dst_freq = float samplerate in
  let p =
    {
      Flac.Encoder.channels;
      bits_per_sample = flac.Flac_format.bits_per_sample;
      sample_rate = samplerate;
      compression_level = Some flac.Flac_format.compression;
      total_samples = None;
    }
  in
  let buf = Strings.Mutable.empty () in
  (* Where the library is in the stream: it seeks back to complete its
     STREAMINFO block once it has written everything. *)
  let position = ref 0 in
  let write chunk =
    position := !position + Bytes.length chunk;
    Strings.Mutable.add_bytes buf chunk
  in
  (* The fLaC header the library writes when created, until it is handed on. *)
  let pending_header = ref None in
  let take () =
    let bytes = Strings.Mutable.flush buf in
    match !pending_header with
      | Some header ->
          pending_header := None;
          Strings.append header bytes
      | None -> bytes
  in
  (* A failure of the seek closure is raised once the library returns: an
     exception must not unwind through its C frames. *)
  let seek_failure = ref None in
  let seek, tell =
    match file_seek with
      | Some seek ->
          ( Some
              (fun offset ->
                if !seek_failure = None then (
                  try
                    sink.Encoder.write (take ());
                    position := Int64.to_int offset;
                    seek !position
                  with exn ->
                    let bt = Printexc.get_raw_backtrace () in
                    seek_failure := Some (exn, bt))),
            Some (fun () -> Int64.of_int !position) )
      | _ -> (None, None)
  in
  let enc =
    Flac.Encoder.create
      ~comments:(comments ~tags:file_form metadata)
      ?picture ?seek ?tell ~write p
  in
  (* What the library writes when it is created: fLaC and its metadata
     blocks. *)
  let header = Strings.Mutable.flush buf in
  pending_header := Some header;
  (* Encodes samples at the stream's rate: those of a frame, and at the end
     those the rate converter still holds. *)
  let encode_converted b start len =
    let b = Audio.sub b start len in
    Flac.Encoder.process enc b;
    take ()
  in
  let encode frame =
    let b = AFrame.pcm frame in
    let len = AFrame.position frame in
    let b, start, len =
      Audio_converter.Samplerate.resample samplerate_converter
        (dst_freq /. src_freq) b 0 len
    in
    encode_converted b start len
  in
  (* The drained samples stay in the library's output until [finish]: its seek
     back to STREAMINFO writes everything pending first. *)
  let stop () =
    let tail = Audio_converter.Samplerate.drain samplerate_converter in
    if 0 < Mm.Audio.length tail then Flac.Encoder.process enc tail;
    Flac.Encoder.finish enc;
    Option.iter
      (fun (exn, bt) -> Printexc.raise_with_backtrace exn bt)
      !seek_failure;
    take ()
  in
  (* The library hands over whole frames: a call's output starts on one. *)
  Encoder.writer_of_encoder
    {
      Encoder.encode_metadata = (fun _ -> ());
      header = (fun () -> header);
      encode;
      stop;
      bitrate = (fun () -> None);
      access_points = None;
      restart_offset = (fun () -> None);
    }
    sink

let () =
  Plug.register Encoder.plug "flac" ~doc:"Flac encoder." (function
    | Encoder.Flac m -> Some (writer m)
    | _ -> None)
