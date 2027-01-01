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

(** Decode native FLAC files and streams, and read their metadata and duration.
*)

let log = Log.make ["decoder"; "flac"]

let flac_input { Decoder.read; lseek; length; _ } =
  let seekable =
    match (lseek, length) with
      | Some seek, Some length ->
          Some { Flac.seek = (fun position -> ignore (seek position)); length }
      | _ -> None
  in
  { Flac.read; seekable }

let create_decoder input =
  let decoder = Flac.Decoder.create (flac_input input) in
  let samplerate = (Flac.Decoder.info decoder).Flac.Decoder.sample_rate in
  let decode buffer =
    match Flac.Decoder.read decoder with
      | Flac.Decoder.Audio samples -> buffer.Decoder.put_pcm ~samplerate samples
      | Gap _ -> log#info "Some audio was lost in damaged data."
      | End -> raise End_of_file
  in
  let seek offset =
    if not (Flac.Decoder.can_seek decoder) then 0
    else (
      let position = Flac.Decoder.position decoder in
      let reached =
        Flac.Decoder.seek decoder (position +. Frame.seconds_of_main offset)
      in
      Frame.main_of_seconds (reached -. position))
  in
  {
    Decoder.decode;
    seek;
    eof = (fun _ -> ());
    close = (fun () -> Flac.Decoder.close decoder);
  }

let with_file filename f =
  let fd = Decoder.openfile filename in
  Fun.protect
    ~finally:(fun () -> Unix.close fd)
    (fun () ->
      let seekable =
        Some
          {
            Flac.seek =
              (fun position -> ignore (Unix.lseek fd position Unix.SEEK_SET));
            length = (fun () -> (Unix.fstat fd).Unix.st_size);
          }
      in
      let decoder =
        Flac.Decoder.create { Flac.read = Unix_utils.read fd; seekable }
      in
      Fun.protect
        ~finally:(fun () -> Flac.Decoder.close decoder)
        (fun () -> f decoder))

(** Configuration keys for flac. *)
let mime_types =
  Dtools.Conf.list
    ~p:(Decoder.conf_mime_types#plug "flac")
    "Mime-types used for guessing FLAC format"
    ~d:["audio/flac"; "audio/x-flac"]

let file_extensions =
  Dtools.Conf.list
    ~p:(Decoder.conf_file_extensions#plug "flac")
    "File extensions used for guessing FLAC format" ~d:["flac"]

let priority =
  Dtools.Conf.int
    ~p:(Decoder.conf_priorities#plug "flac")
    "Priority for the flac decoder" ~d:1

let file_type filename =
  with_file filename (fun decoder ->
      let { Flac.Decoder.sample_rate; channels; _ } =
        Flac.Decoder.info decoder
      in
      log#important "Libflac recognizes %s as FLAC (%dHz,%d channels)."
        (Lang_string.quote_string filename)
        sample_rate channels;
      Some
        (Frame.Fields.make
           ~audio:(Content.Audio.format_of_channels channels)
           ()))

let file_decoder ~metadata:_ ~ctype filename =
  Decoder.opaque_file_decoder ~filename ~ctype create_decoder

let () =
  Plug.register Decoder.decoders "flac"
    ~doc:
      "Use libflac to decode any file or stream if its MIME type or file \
       extension is appropriate."
    {
      Decoder.priority = (fun () -> priority#get);
      file_extensions = (fun () -> Some file_extensions#get);
      mime_types = (fun () -> Some mime_types#get);
      file_type = (fun ~metadata:_ ~ctype:_ filename -> file_type filename);
      file_decoder = Some file_decoder;
      stream_decoder = Some (fun ~ctype:_ _ -> Some create_decoder);
    }

let log = Log.make ["metadata"; "flac"]

let get_tags ~metadata:_ ~extension ~mime file =
  if
    not
      (Decoder.test_file ~log ~extension ~mime ~mimes:(Some mime_types#get)
         ~extensions:(Some file_extensions#get) file)
  then raise Not_found;
  with_file file (fun decoder ->
      (Flac.Decoder.info decoder).Flac.Decoder.comments)

let metadata_decoder_priority =
  Dtools.Conf.int
    ~p:(Request.conf_metadata_decoder_priorities#plug "flac")
    "Priority for the flac metadata decoder" ~d:1

let () =
  Plug.register Request.mresolvers "flac" ~doc:""
    {
      Request.priority = (fun () -> metadata_decoder_priority#get);
      resolver = get_tags;
    }

let check filename =
  List.mem (Magic_mime.lookup filename) mime_types#get
  ||
    try
      ignore (file_type filename);
      true
    with _ -> false

let dresolver ~metadata:_ file =
  if not (check file) then raise Not_found;
  match with_file file Flac.Decoder.duration with
    | Some duration when 0. < duration -> duration
    | _ -> raise Not_found

let () =
  Plug.register Request.dresolvers "flac" ~doc:"Compute duration of flac files."
    {
      dpriority = (fun () -> priority#get);
      file_extensions = (fun () -> file_extensions#get);
      dresolver;
    }
