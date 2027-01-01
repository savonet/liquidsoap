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

let raise_error = Format_builders.raise_error ~pos:None

let removed name =
  raise_error
    (Printf.sprintf
       "%%%s was removed in Liquidsoap 2.5.0: use %%ffmpeg, e.g. \
        %%ffmpeg(format=\"ogg\", %s)"
       name
       (match name with
         | "theora" -> "%video(codec=\"libtheora\")"
         | _ -> "%audio(codec=\"libspeex\")"))

let make_audio name params =
  match name with
    | "vorbis" -> Lang_vorbis.make params
    | "vorbis.cbr" -> Lang_vorbis.make_cbr params
    | "vorbis.abr" -> Lang_vorbis.make_abr params
    | "opus" -> Lang_opus.make params
    | "flac" -> Lang_flac.make_ogg params
    | "theora" | "speex" -> removed name
    | _ -> raise_error (Printf.sprintf "%%ogg cannot hold %%%s" name)

let make params =
  let audio =
    List.fold_left
      (fun audio param ->
        match (audio, param) with
          | None, `Encoder (name, params) -> Some (make_audio name params)
          (* A removed or unknown stream is the error to report first. *)
          | Some _, `Encoder (name, params) ->
              ignore (make_audio name params);
              raise_error "%ogg takes a single stream"
          | _, param -> Format_builders.raise_generic_error param)
      None params
  in
  Format_value.Ogg { Ogg_format.audio }

let () =
  Format_builders.register "ogg" make;
  List.iter
    (fun name -> Encoder_types.register name (fun _ -> removed name))
    ["theora"; "speex"]
