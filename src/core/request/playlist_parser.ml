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

(** Plug for playlist parsing, in which [src/playlists] plugins come. *)

module Http = Liq_http

let log = Log.make ["playlist parser"]

let conf_playlist =
  Dtools.Conf.void ~p:(Configure.conf#plug "playlist") "Playlist formats"

let conf_cue_in_metadata =
  Dtools.Conf.string
    ~p:(conf_playlist#plug "cue_in_metadata")
    ~d:"liq_cue_in" "Cue in metadata for playlists with track index."
    ~comments:
      [
        "Some playlists format, such as CUE files specify index points to start";
        "tracks playback. In this case, tracks are resolved to a annotate: \
         request with";
        "a cue-in metadata containing the index. If you want to make use of \
         this index,";
        "you should specify here what label you want for this metadata.";
      ]

let conf_cue_out_metadata =
  Dtools.Conf.string
    ~p:(conf_playlist#plug "cue_out_metadata")
    ~d:"liq_cue_out" "Cue out metadata for playlists with track index."
    ~comments:
      [
        "Some playlists format, such as CUE files specify index points to start";
        "tracks playback. In this case, tracks are resolved to a annotate: \
         request with";
        "a cue-in metadata containing the index. If you want to make use of \
         this index,";
        "you should specify here what label you want for this metadata.";
      ]

let conf_max_size =
  Dtools.Conf.int
    ~p:(conf_playlist#plug "max_size")
    ~d:(16 * 1024 * 1024)
    "Maximum size, in bytes, of a playlist file. Larger files are not parsed."

let head_size = 16384

(** Read a playlist file, or return the reason it cannot be one. Only the head
    is read before deciding, so media files are rejected without loading them.
*)
let read_content filename =
  In_channel.with_open_bin filename (fun ic ->
      let size = Int64.to_int (In_channel.length ic) in
      if size > conf_max_size#get then
        Error (Printf.sprintf "file is too large (%d bytes)" size)
      else (
        let head = really_input_string ic (min size head_size) in
        (* Text playlists, whatever their 8-bit charset, never contain NUL. *)
        if String.contains head '\000' then Error "content is binary"
        else Ok (head ^ In_channel.input_all ic)))

(** A playlist is list of metadatas,uri *)
type playlist = ((string * string) list * string) list

type parser = ?pwd:string -> string -> playlist

(** A plugin is a boolean and a parsing function *)
type plugin = {
  mimes : string list;
  (* true if the format can be automatically detected *)
  strict : bool;
  (* The parser is expected to respect the order
     of the files in the playlist. *)
  parser : parser;
}

(** Parsers are given a string and return a list of metadatas,uri, if possible.
*)
let parsers : plugin Plug.t =
  Plug.create ~doc:"Method to parse playlist." "playlist formats"

let get_file ?pwd file =
  match pwd with
    | Some pwd ->
        if Http.is_url pwd && not (Http.is_url file) then pwd ^ file
        else (
          let f = Filename.concat pwd file in
          if Sys.file_exists f then f else file)
    | None -> file

let mime_of_extension =
  [
    (".m3u", "audio/x-mpegurl");
    (".m3u8", "application/x-mpegURL");
    (".pls", "audio/x-scpls");
    (".cue", "application/x-cue");
    (".xspf", "application/xspf+xml");
    (".asx", "audio/x-ms-asx");
    (".smil", "application/smil");
    (".xml", "application/xml");
    (".rss", "application/rss+xml");
  ]

let has_scheme uri =
  match String.index_opt uri ':' with
    (* Single letter: a Windows drive. *)
    | Some i when i > 1 ->
        String.for_all
          (function
            | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '+' | '.' | '-' -> true
            | _ -> false)
          (String.sub uri 0 i)
    | _ -> false

(* Any text is a valid headerless M3U, so a non-strict match only counts when
   it points at something real. *)
let plausible entries =
  List.exists (fun (_, uri) -> has_scheme uri || Sys.file_exists uri) entries

let search_valid ?pwd string =
  let plugins = Plug.entries parsers in
  (* Try strict plugins first *)
  let compare (_, a) (_, b) = compare b.strict a.strict in
  let plugins = List.sort compare plugins in
  match
    List.find_map
      (fun (format, plugin) ->
        match plugin.parser ?pwd string with
          | d when plugin.strict || plausible d -> Some (format, d)
          | _ ->
              log#info
                "Content is not a %s playlist: no entry is a URI or an \
                 existing file"
                format;
              None
          | exception _ ->
              log#info "Content is not a %s playlist" format;
              None)
      plugins
  with
    | Some (format, d) ->
        log#important "Playlist detected as %s with %d entries" format
          (List.length d);
        d
    | None ->
        log#important "Content does not match any playlist format";
        raise Not_found

let parse_with_mime ~pwd mime content =
  match
    List.find_opt
      (fun (_, { mimes }) -> List.mem mime mimes)
      (Plug.entries parsers)
  with
    | None ->
        log#important "Unknown mime type %s, trying autodetection." mime;
        None
    | Some (format, { parser }) -> (
        match parser ~pwd content with
          | entries -> Some entries
          | exception exn ->
              log#important
                "Content is not a valid %s playlist (%s), trying autodetection."
                format (Printexc.to_string exn);
              None)

(** Parse [content], read from [filename]. The format comes from [mime], then
    from the file extension, then from the content itself. Raises [Not_found]
    when no format matches. *)
let parse ?mime ~pwd ~filename content =
  let mime =
    match mime with
      | Some _ -> mime
      | None ->
          List.assoc_opt
            (String.lowercase_ascii (Filename.extension filename))
            mime_of_extension
  in
  match Option.bind mime (fun mime -> parse_with_mime ~pwd mime content) with
    | Some entries -> entries
    | None -> search_valid ~pwd content
