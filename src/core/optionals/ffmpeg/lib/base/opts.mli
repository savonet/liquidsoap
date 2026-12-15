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

(** Option tables handed to libav, and the one error that reports what libav
    left unconsumed (encoder.md §4, decoder.md §4.3). *)

val of_list : Liquidsoap_ffmpeg_formats.Encoder_format.opts -> Avutil.opts

(** [Unrecognized options: <scope>: k=v, …; <scope>: …], scopes with no leftover
    left out; [None] when nothing is left. *)
val unused_message : (string * Avutil.opts) list -> string option

val string_of_value : Avutil.value -> string

(** One per input, so the hint of a refused TLS open is logged once whatever its
    reconnects.

    It names the options as [input.ffmpeg] arguments or as [key=value]. *)
type tls_hint

val tls_hint : [ `Arguments | `Options ] -> tls_hint

(** Runs every URL open with [tls_verify=1] in [opts] unless [opts] sets
    [tls_verify] or [verify], and hints once per [hint] at the ways out when a
    TLS URL then fails as a refused certificate does.

    The added entry is removed afterwards, so a URL without TLS never reports it
    unused. *)
val with_tls_verify :
  log:Log.t -> hint:tls_hint -> url:string -> Avutil.opts -> (unit -> 'a) -> 'a

(** [names_flag opts name] is [true] when a string [flags] option sets or clears
    [name] ([+name] or [-name]). *)
val names_flag : Liquidsoap_ffmpeg_formats.Encoder_format.opts -> string -> bool

(** [add_named_flag opts name] appends [+name] to the [flags] option, unless it
    already names [name]. A numeric [flags] is left as written. *)
val add_named_flag :
  Liquidsoap_ffmpeg_formats.Encoder_format.opts ->
  string ->
  Liquidsoap_ffmpeg_formats.Encoder_format.opts

(** [add_flag opts ~name flag] combines [flag] into the [flags] option: OR-ed
    into a number, [+name] appended to a string (encoder-format.md §8). *)
val add_flag :
  Liquidsoap_ffmpeg_formats.Encoder_format.opts ->
  name:string ->
  int ->
  Liquidsoap_ffmpeg_formats.Encoder_format.opts
