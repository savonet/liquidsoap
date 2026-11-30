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
let utf8_bom = "\xEF\xBB\xBF"

let input_head ic =
  let buf = Bytes.create head_size in
  let rec fill pos =
    if pos = head_size then pos
    else (
      match In_channel.input ic buf pos (head_size - pos) with
        | 0 -> pos
        | n -> fill (pos + n))
  in
  Bytes.sub_string buf 0 (fill 0)

(* Text playlists, whatever their 8-bit charset, never contain NUL. UTF-16
   does, and is told apart by its byte order mark. *)
let is_binary head =
  String.contains head '\000'
  && not
       (String.starts_with ~prefix:"\xFF\xFE" head
       || String.starts_with ~prefix:"\xFE\xFF" head)

let strip_utf8_bom s =
  if String.starts_with ~prefix:utf8_bom s then
    String.sub s 3 (String.length s - 3)
  else s

(** Read a playlist file, or return the reason it cannot be one. Only the head
    is read before deciding, so media files are rejected without loading them.
    Pipes have no size to check beforehand and are read in full. *)
let read_content filename =
  let max_size = conf_max_size#get in
  try
    In_channel.with_open_bin filename (fun ic ->
        let stats = Unix.fstat (Unix.descr_of_in_channel ic) in
        if stats.Unix.st_kind = Unix.S_REG && stats.Unix.st_size > max_size then
          Error (Printf.sprintf "file is too large (%d bytes)" stats.st_size)
        else (
          let head = input_head ic in
          if is_binary head then Error "content is binary"
          else Ok (strip_utf8_bom (head ^ In_channel.input_all ic))))
  with Sys_error message | Unix.Unix_error (_, _, message) -> Error message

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

(* A word followed by a colon, as in "Note: ...", is not enough: the scheme
   must be followed by "//" or name a registered protocol, e.g. annotate. *)
let is_uri uri =
  match String.index_opt uri ':' with
    (* Single letter: a Windows drive. *)
    | Some i when i > 1 ->
        let scheme = String.sub uri 0 i in
        String.for_all
          (function
            | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '+' | '.' | '-' -> true
            | _ -> false)
          scheme
        && (String.starts_with ~prefix:"//"
              (String.sub uri (i + 1) (String.length uri - i - 1))
           || Plug.get Request.protocols scheme <> None)
    | _ -> false

(* Any text is a valid headerless M3U, so a non-strict match only counts when
   it points at something real, or the file extension says it is one. *)
let plausible content entries =
  String.starts_with ~prefix:"#EXTM3U" content
  || List.exists (fun (_, uri) -> is_uri uri || Sys.file_exists uri) entries

(** The format of [string] and its entries, among formats other than [except].
    Strict formats are tried first. *)
let detect ?pwd ?except string =
  let plugins =
    List.filter
      (fun (format, _) -> Some format <> except)
      (Plug.entries parsers)
  in
  let compare (_, a) (_, b) = compare b.strict a.strict in
  List.find_map
    (fun (format, plugin) ->
      match plugin.parser ?pwd string with
        | d when plugin.strict || plausible string d -> Some (format, d)
        | _ ->
            log#info
              "Content is not a %s playlist: no entry is a URI or an existing \
               file"
              format;
            None
        | exception _ ->
            log#info "Content is not a %s playlist" format;
            None)
    (List.sort compare plugins)

let search_valid ?pwd string =
  match detect ?pwd string with
    | Some (format, d) ->
        log#important "Playlist detected as %s with %d entries" format
          (List.length d);
        d
    | None ->
        log#important "Content does not match any playlist format";
        raise Not_found

let format_of_mime mime =
  Option.map fst
    (List.find_opt
       (fun (_, { mimes }) -> List.mem mime mimes)
       (Plug.entries parsers))

let parse_with_mime ~pwd mime content =
  match format_of_mime mime with
    | None ->
        log#important "Unknown mime type %s, trying autodetection." mime;
        None
    | Some format -> (
        match (Option.get (Plug.get parsers format)).parser ~pwd content with
          | entries -> Some entries
          | exception exn ->
              log#important
                "Content is not a valid %s playlist (%s), trying autodetection."
                format (Printexc.to_string exn);
              None)

(* A file whose content is not in the format its extension names is a user
   error: it is reported, naming the real format when one matches, and not
   parsed. *)
let parse_by_extension ~pwd ~filename format content =
  let { strict; parser } = Option.get (Plug.get parsers format) in
  let parse_expected () =
    match parser ~pwd content with
      | entries -> Some entries
      | exception _ -> None
  in
  match if strict then parse_expected () else None with
    | Some entries -> entries
    | None -> (
        match detect ~pwd ~except:format content with
          | Some (actual, _) ->
              log#important
                "%s: the extension says %s but the content is %s. Rename the \
                 file or set its mime type."
                (Lang_string.quote_string filename)
                format actual;
              raise Not_found
          | None -> (
              match if strict then None else parse_expected () with
                | Some entries -> entries
                | None ->
                    log#important
                      "%s: the extension says %s but the content does not \
                       match."
                      (Lang_string.quote_string filename)
                      format;
                    raise Not_found))

(** Parse [content], read from [filename]. The format comes from [mime], then
    from the file extension, then from the content itself. Raises [Not_found]
    when no format matches. *)
let parse ?mime ~pwd ~filename content =
  match mime with
    | Some mime -> (
        match parse_with_mime ~pwd mime content with
          | Some entries -> entries
          | None -> search_valid ~pwd content)
    | None -> (
        match
          Option.bind
            (List.assoc_opt
               (String.lowercase_ascii (Filename.extension filename))
               mime_of_extension)
            format_of_mime
        with
          | Some format -> parse_by_extension ~pwd ~filename format content
          | None -> search_valid ~pwd content)
