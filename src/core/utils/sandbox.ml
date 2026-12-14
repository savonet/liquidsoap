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

let log = Log.make ["sandbox"]

let conf_sandbox =
  Dtools.Conf.bool
    ~p:(Configure.conf#plug "sandbox")
    ~d:false "Sandboxing for external processes."
    ~comments:
      [
        "Only applies to `process.run`. When enabled, processes that cannot be";
        "sandboxed are never run: Liquidsoap refuses to start, and later";
        "calls raise an error of kind `\"sandbox\"`.";
        "With `settings.sandbox.shell := false`, the command is still parsed";
        "by the outer `/bin/sh`: unquoted `$(...)` written in it runs outside";
        "the sandbox. Quote data with `process.quote`.";
      ]

let tmpdir = Filename.get_temp_dir_name ()

let conf_setenv =
  let f = Printf.sprintf "%s=%s" in
  let default_env =
    [f "TEMPDIR" tmpdir; f "TEMP" tmpdir; f "TMPDIR" tmpdir; f "TMP" tmpdir]
  in
  Dtools.Conf.list
    ~p:(conf_sandbox#plug "setenv")
    ~d:default_env "Additional default environment variables."

let get_setenv () =
  List.fold_left
    (fun cur s ->
      match String.split_on_char '=' s with
        | [] -> cur
        | lbl :: l -> (lbl, String.concat "=" l) :: cur)
    [] conf_setenv#get

let conf_unsetenv =
  Dtools.Conf.list
    ~p:(conf_sandbox#plug "unsetenv")
    ~d:[] "Environment variables to unset."

let conf_binary =
  Dtools.Conf.string
    ~p:(conf_sandbox#plug "binary")
    ~d:"bwrap" "Sandbox binary to use."

let conf_rw =
  let rw = [tmpdir] in
  let rw = match Sys.getenv_opt "HOME" with Some h -> h :: rw | None -> rw in
  Dtools.Conf.list ~p:(conf_sandbox#plug "rw") ~d:rw
    "Read/write directories. Default: `[$HOME;$TMPDIR]`."

let conf_ro =
  Dtools.Conf.list ~p:(conf_sandbox#plug "ro") ~d:["/"] "Read-only directories"

let conf_network =
  Dtools.Conf.bool ~p:(conf_sandbox#plug "network") ~d:true "Enable network"

let conf_shell =
  Dtools.Conf.bool
    ~p:(conf_sandbox#plug "shell")
    ~d:true "Run command inside shell."
    ~comments:
      [
        "When disabled, the command is still parsed by the outer `/bin/sh`:";
        "unquoted `$(...)` written in it runs outside the sandbox. Quote data";
        "with `process.quote`.";
      ]

let conf_shell_path =
  let d =
    match Sys.getenv_opt "SHELL" with Some shell -> shell | None -> "/bin/sh"
  in
  Dtools.Conf.string ~p:(conf_shell#plug "path") ~d
    "Patch to shell binary. Defaults to `$SHELL` if set and \"/bin/sh\" \
     otherwise."

let find_binary () =
  if not Sys.unix then Error "sandboxing is only available on Linux"
  else (
    match Utils.which_opt ~path:(Configure.path ()) conf_binary#get with
      | Some binary -> Ok binary
      | None ->
          Error
            (Printf.sprintf "sandbox binary %S was not found" conf_binary#get))

let unavailable_message reason =
  Printf.sprintf
    "Sandboxing is enabled but %s. Install bubblewrap, set \
     `settings.sandbox.binary` to its path, or disable sandboxing explicitly \
     with `settings.sandbox := false`."
    reason

let binary ~pos () =
  match find_binary () with
    | Ok binary -> binary
    | Error reason ->
        Runtime_error.raise ~pos ~message:(unavailable_message reason) "sandbox"

let log_settings binary =
  log#important "Sandboxing external processes using bubblewrap at %s" binary;
  log#important "Set environment variables: %s"
    (String.concat ", "
       (List.map (fun (lbl, v) -> Printf.sprintf "%s=%S" lbl v) (get_setenv ())));
  log#important "Unset environment variables: %s"
    (String.concat ", " conf_unsetenv#get);
  log#important "Network allowed: %b" conf_network#get;
  log#important "Read-only directories: %s" (String.concat ", " conf_ro#get);
  log#important "Read/write directories: %s" (String.concat ", " conf_rw#get)

let () =
  Lifecycle.before_start ~name:"sandbox start" (fun () ->
      if not conf_sandbox#get then log#important "Sandboxing disabled"
      else (
        match find_binary () with
          | Ok binary -> log_settings binary
          | Error reason ->
              Printf.eprintf "FATAL ERROR: %s\n" (unavailable_message reason);
              flush_all ();
              exit 1))

let bwrap_args ~rw ~ro ~network () =
  let setenv =
    List.concat_map (fun (lbl, v) -> ["--setenv"; lbl; v]) (get_setenv ())
  in
  let unsetenv =
    List.concat_map (fun lbl -> ["--unsetenv"; lbl]) conf_unsetenv#get
  in
  let ro = List.concat_map (fun path -> ["--ro-bind"; path; path]) ro in
  let rw = List.concat_map (fun path -> ["--bind"; path; path]) rw in
  let network = if network then [] else ["--unshare-net"] in
  List.concat
    [
      ["--new-session"];
      network;
      setenv;
      unsetenv;
      ro;
      rw;
      ["--proc"; "/proc"; "--dev"; "/dev"];
    ]

(* Callers run the result with [/bin/sh -c]: only POSIX single quotes keep that
   outer shell from expanding a sandbox argument before bwrap starts.

   Without [settings.sandbox.shell], the command stays a command line parsed by
   that outer shell. *)
let bwrap_cmd ~pos ~rw ~ro ~network cmd =
  let args = binary ~pos () :: bwrap_args ~rw ~ro ~network () in
  let args = String.concat " " (List.map Filename.quote args) in
  if conf_shell#get then
    String.concat " "
      [args; Filename.quote conf_shell_path#get; "-c"; Filename.quote cmd]
  else Printf.sprintf "%s %s" args cmd

let cmd ~pos ?(rw = conf_rw#get) ?(ro = conf_ro#get)
    ?(network = conf_network#get) cmd =
  if not conf_sandbox#get then cmd
  else (
    let cmd = bwrap_cmd ~pos ~rw ~ro ~network cmd in
    log#debug "Command: %s" cmd;
    cmd)
