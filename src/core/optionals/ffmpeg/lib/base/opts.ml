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

let of_list l =
  let table = Hashtbl.create (List.length l) in
  List.iter (fun (k, v) -> Hashtbl.replace table k (v :> Avutil.value)) l;
  table

let string_of_value : Avutil.value -> string = function
  | `String s -> Lang_string.quote_string s
  | `Int i -> string_of_int i
  | `Int64 i -> Int64.to_string i
  | `Float f -> Utils.string_of_float f

let tls_verify_names = ["tls_verify"; "verify"]
let tls_protocols = ["https"; "tls"; "rtmps"; "rtmpts"]

type tls_hint = { syntax : [ `Arguments | `Options ]; given : bool Atomic.t }

let tls_hint syntax = { syntax; given = Atomic.make false }

(* A nesting protocol names TLS in front of the URL: [cache:https://…],
   [hls+https://…]. *)
let is_tls_url url =
  match String.split_on_char '/' url with
    | protocols :: _ :: _ ->
        List.exists
          (fun p -> List.mem (String.lowercase_ascii p) tls_protocols)
          (List.concat_map (String.split_on_char '+')
             (String.split_on_char ':' protocols))
    | _ -> false

(* Every TLS backend reports a refused certificate as AVERROR(EIO), Schannel as
   AVERROR_UNKNOWN, and neither tells it from other handshake failures.

   EIO is 5 on every system FFmpeg supports. *)
let may_be_tls_refusal = function
  | Avutil.Error (`Other -5 | `Unknown) -> true
  | _ -> false

let hint_tls_refusal ~(log : Log.t) ~url hint =
  if not (Atomic.exchange hint.given true) then (
    let ca_file, no_verify =
      match hint.syntax with
        | `Arguments ->
            ( {|string_args=[("ca_file", path)]|},
              {|int_args=[("tls_verify", 0)]|} )
        | `Options -> ({|ca_file=<path>|}, {|tls_verify=0|})
    in
    log#important
      "Opening %s failed, maybe because its TLS certificate cannot be \
       verified: pass %s to trust the server's authority, or %s to accept any \
       certificate."
      url ca_file no_verify)

(* FFmpeg before 9 accepts any server certificate unless [tls_verify] is set.

   It reaches TLS opened under the URL's protocol, but not the segments a
   demuxer such as HLS opens with its own option table. *)
let with_tls_verify ~log ~hint ~url opts open_url =
  if List.exists (Hashtbl.mem opts) tls_verify_names then open_url ()
  else (
    Hashtbl.replace opts "tls_verify" (`Int 1);
    Fun.protect
      ~finally:(fun () -> Hashtbl.remove opts "tls_verify")
      (fun () ->
        try open_url ()
        with exn when may_be_tls_refusal exn && is_tls_url url ->
          let bt = Printexc.get_raw_backtrace () in
          hint_tls_refusal ~log ~url hint;
          Printexc.raise_with_backtrace exn bt))

let unused_message scopes =
  let scopes =
    List.filter_map
      (fun (scope, table) ->
        if Hashtbl.length table = 0 then None
        else (
          let entries =
            List.sort compare
              (Hashtbl.fold
                 (fun k v l ->
                   Printf.sprintf "%s=%s" k (string_of_value v) :: l)
                 table [])
          in
          Some (Printf.sprintf "%s: %s" scope (String.concat ", " entries))))
      scopes
  in
  match scopes with
    | [] -> None
    | l -> Some ("Unrecognized options: " ^ String.concat "; " l)

let names_flag opts name =
  match List.assoc_opt "flags" opts with
    | Some (`String s) ->
        List.mem name
          (List.concat_map (String.split_on_char '-')
             (String.split_on_char '+' s))
    | _ -> false

let add_named_flag opts name =
  match List.assoc_opt "flags" opts with
    | _ when names_flag opts name -> opts
    | Some (`String s) ->
        Liquidsoap_ffmpeg_formats.Encoder_format.set opts "flags"
          (`String (s ^ "+" ^ name))
    | None ->
        Liquidsoap_ffmpeg_formats.Encoder_format.set opts "flags"
          (`String ("+" ^ name))
    | Some _ -> opts

let add_flag opts ~name flag =
  let flags : Liquidsoap_ffmpeg_formats.Encoder_format.value =
    match List.assoc_opt "flags" opts with
      | Some (`Int i) -> `Int (i lor flag)
      | Some (`Int64 i) -> `Int64 (Int64.logor i (Int64.of_int flag))
      | Some (`String s) -> `String (s ^ "+" ^ name)
      | Some (`Float _) | None -> `Int flag
  in
  Liquidsoap_ffmpeg_formats.Encoder_format.set opts "flags" flags
