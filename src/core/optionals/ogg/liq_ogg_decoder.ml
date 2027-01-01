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

(** Decode Ogg files and streams, and read their metadata and duration. *)

let log = Log.make ["decoder"; "ogg"]

(** Filled by the codec modules. *)
let decoders : Ogg.Codec.Decoder.t list ref = ref []

let register_decoder decoder = decoders := decoder :: !decoders
let create_reader input = Ogg.Reader.create ~decoders:!decoders input

let metadata_of_link { Ogg.Reader.vendor; comments; _ } =
  Frame.Metadata.from_list
    (("vendor", vendor)
    :: List.map
         (fun (key, value) -> (String.lowercase_ascii key, value))
         comments)

let ogg_input { Decoder.read; lseek; length; _ } =
  let seekable =
    match (lseek, length) with
      | Some seek, Some length ->
          Some { Ogg.seek = (fun position -> ignore (seek position)); length }
      | _ -> None
  in
  { Ogg.read; seekable }

(* The request already has the metadata of a file's first link, and the later
   links of a file belong to the same track. *)
let create_decoder source input =
  let reader = create_reader (ogg_input input) in
  let link = ref (Ogg.Reader.link reader) in
  let first = ref true in
  let start_link { Decoder.generator; _ } next =
    link := next;
    if source = `Stream && not !first then Generator.add_track_mark generator;
    if source = `Stream || not !first then
      Generator.add_metadata generator (metadata_of_link next);
    first := false
  in
  let decode buffer =
    match Ogg.Reader.read reader with
      | Ogg.Reader.Link next -> start_link buffer next
      | Audio samples ->
          buffer.Decoder.put_pcm ~samplerate:!link.Ogg.Reader.sample_rate
            samples
      | Gap _ -> log#info "Some audio was lost in damaged data."
      | Skipped reason -> log#important "Skipping a stream: %s" reason
      | End -> raise End_of_file
  in
  let seek offset =
    if not (Ogg.Reader.can_seek reader) then 0
    else (
      let position = Ogg.Reader.position reader in
      let reached =
        Ogg.Reader.seek reader (position +. Frame.seconds_of_main offset)
      in
      Frame.main_of_seconds (reached -. position))
  in
  {
    Decoder.decode;
    seek;
    eof = (fun _ -> ());
    close = (fun () -> Ogg.Reader.close reader);
  }

let with_file filename f =
  let fd = Decoder.openfile filename in
  Fun.protect
    ~finally:(fun () -> Unix.close fd)
    (fun () ->
      let seekable =
        Some
          {
            Ogg.seek =
              (fun position -> ignore (Unix.lseek fd position Unix.SEEK_SET));
            length = (fun () -> (Unix.fstat fd).Unix.st_size);
          }
      in
      let reader = create_reader { Ogg.read = Unix_utils.read fd; seekable } in
      Fun.protect
        ~finally:(fun () -> Ogg.Reader.close reader)
        (fun () -> f reader))

(* Only the audio is announced: another decoder takes the file when its video is
   asked for. *)
let file_type ~metadata:_ ~ctype:_ filename =
  with_file filename (fun reader ->
      let { Ogg.Reader.codec; channels; others; _ } = Ogg.Reader.link reader in
      log#info "File %s recognized as %s with %d channel(s)%s."
        (Lang_string.quote_string filename)
        codec channels
        (if others = [] then "" else ", ignoring: " ^ String.concat ", " others);
      Some
        (Frame.Fields.make
           ~audio:
             (Frame_base.format_of_channels ~pcm_kind:Content.Audio.kind
                channels)
           ()))

let mime_types =
  Dtools.Conf.list
    ~p:(Decoder.conf_mime_types#plug "ogg")
    ~d:
      [
        "application/ogg";
        "application/x-ogg";
        "audio/x-ogg";
        "audio/ogg";
        "video/ogg";
      ]
    "Mime-types used for guessing OGG format."

let file_extensions =
  Dtools.Conf.list
    ~p:(Decoder.conf_file_extensions#plug "ogg")
    "File extensions used for guessing OGG format"
    ~d:["ogv"; "oga"; "ogx"; "ogg"; "opus"]

let priority =
  Dtools.Conf.int
    ~p:(Decoder.conf_priorities#plug "ogg")
    "Priority for the OGG decoder" ~d:15

let create_file_decoder ~metadata:_ ~ctype filename =
  Decoder.opaque_file_decoder ~filename ~ctype (create_decoder `File)

let create_stream_decoder ~ctype _ =
  if Frame.Fields.mem Frame.Fields.video ctype then None
  else Some (create_decoder `Stream)

let () =
  Plug.register Decoder.decoders "ogg"
    ~doc:"Decode Ogg files and streams of Vorbis, Opus or FLAC audio."
    {
      Decoder.priority = (fun () -> priority#get);
      file_extensions = (fun () -> Some file_extensions#get);
      mime_types = (fun () -> Some mime_types#get);
      file_type;
      file_decoder = Some create_file_decoder;
      stream_decoder = Some create_stream_decoder;
    }

let get_tags ~metadata:_ ~extension ~mime file =
  if
    not
      (Decoder.test_file ~log ~extension ~mime ~mimes:(Some mime_types#get)
         ~extensions:(Some file_extensions#get) file)
  then raise Not_found;
  with_file file (fun reader -> (Ogg.Reader.link reader).Ogg.Reader.comments)

let metadata_decoder_priority =
  Dtools.Conf.int
    ~p:(Request.conf_metadata_decoder_priorities#plug "ogg")
    "Priority for the ogg metadata decoder" ~d:1

let () =
  Plug.register Request.mresolvers "ogg" ~doc:""
    {
      Request.priority = (fun () -> metadata_decoder_priority#get);
      resolver = get_tags;
    }

let get_duration ~metadata:_ file =
  match with_file file Ogg.Reader.duration with
    | Some duration when 0. < duration -> duration
    | _ -> raise Not_found

let () =
  Plug.register Request.dresolvers "ogg" ~doc:"Duration of Ogg files."
    {
      Request.dpriority = (fun () -> priority#get);
      file_extensions = (fun () -> file_extensions#get);
      dresolver = get_duration;
    }
