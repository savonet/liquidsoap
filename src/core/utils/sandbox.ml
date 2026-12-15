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
        "the sandbox. Quote data with `process.quote`, or use `args`, which";
        "runs the sandbox binary directly.";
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
        "`process.run` with `args` runs its program directly, with no shell.";
      ]

let conf_shell_path =
  let d =
    match Sys.getenv_opt "SHELL" with Some shell -> shell | None -> "/bin/sh"
  in
  Dtools.Conf.string ~p:(conf_shell#plug "path") ~d
    "Patch to shell binary. Defaults to `$SHELL` if set and \"/bin/sh\" \
     otherwise."

let is_executable path =
  try
    Unix.access path [Unix.X_OK];
    true
  with Unix.Unix_error _ -> false

(* A bare name is looked up in the search path only, never in the current
   directory. *)
let resolve_binary name =
  if String.contains name '/' then
    if is_executable name then Some name else None
  else
    List.find_opt is_executable
      (List.map (fun dir -> Filename.concat dir name) (Configure.path ()))

let trial_args () =
  List.concat
    [
      ["--new-session"];
      (if conf_network#get then [] else ["--unshare-net"]);
      ["--ro-bind"; "/"; "/"; "--proc"; "/proc"; "--dev"; "/dev"; "true"];
    ]

let rec waitpid pid =
  try snd (Unix.waitpid [] pid)
  with Unix.Unix_error (Unix.EINTR, _, _) -> waitpid pid

let describe_status = function
  | Unix.WEXITED code -> Printf.sprintf "exit code %d" code
  | Unix.WSIGNALED signal -> Printf.sprintf "killed by signal %d" signal
  | Unix.WSTOPPED signal -> Printf.sprintf "stopped by signal %d" signal

let one_line s =
  String.concat " "
    (List.filter (( <> ) "")
       (List.map String.trim (String.split_on_char '\n' s)))

(** Runs [binary] once with the flags every sandboxed process uses, so that a
    binary that is installed but cannot create a sandbox is refused. *)
let trial binary =
  let devnull = Unix.openfile "/dev/null" [Unix.O_RDWR] 0 in
  let err_read, err_write = Unix.pipe ~cloexec:true () in
  let err_channel = Unix.in_channel_of_descr err_read in
  Fun.protect
    ~finally:(fun () -> close_in_noerr err_channel)
    (fun () ->
      let pid =
        Fun.protect
          ~finally:(fun () ->
            Unix.close err_write;
            Unix.close devnull)
          (fun () ->
            Unix.create_process binary
              (Array.of_list (binary :: trial_args ()))
              devnull devnull err_write)
      in
      let stderr = In_channel.input_all err_channel in
      match waitpid pid with
        | Unix.WEXITED 0 -> Ok ()
        | status ->
            Error
              (Printf.sprintf "could not create a sandbox (%s)%s"
                 (describe_status status)
                 (match one_line stderr with "" -> "" | s -> ": " ^ s)))

(* Only a successful trial is cached: a failing binary is tried again at the
   next call. *)
let trusted_binary = Atomic.make None

let check_binary name binary =
  if Atomic.get trusted_binary = Some binary then Ok binary
  else (
    match trial binary with
      | Ok () ->
          Atomic.set trusted_binary (Some binary);
          Ok binary
      | Error reason ->
          Error (Printf.sprintf "sandbox binary %S %s" name reason)
      | exception Unix.Unix_error (error, _, _) ->
          Error
            (Printf.sprintf "sandbox binary %S could not be run: %s" name
               (Unix.error_message error)))

let find_binary () =
  let name = conf_binary#get in
  if not Sys.unix then Error "sandboxing is only available on Linux"
  else (
    match resolve_binary name with
      | Some binary -> check_binary name binary
      | None -> Error (Printf.sprintf "sandbox binary %S was not found" name))

let unavailable_message reason =
  Printf.sprintf
    "Sandboxing is enabled but %s. Check that bubblewrap is installed and can \
     create namespaces, set `settings.sandbox.binary` to its path, or disable \
     sandboxing explicitly with `settings.sandbox := false`."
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

let path_depth path =
  List.length (List.filter (( <> ) "") (String.split_on_char '/' path))

(* Mounts are applied in order, so a parent mounted after its child would hide
   it: they go parents first, whatever their mode. *)
let mount_args ~rw ~ro =
  let mounts =
    List.map (fun path -> ("--ro-bind", path)) ro
    @ List.map (fun path -> ("--bind", path)) rw
  in
  let mounts =
    List.stable_sort
      (fun (_, path) (_, path') -> compare (path_depth path) (path_depth path'))
      mounts
  in
  List.concat_map (fun (flag, path) -> [flag; path; path]) mounts

let bwrap_args ~rw ~ro ~network () =
  let setenv =
    List.concat_map (fun (lbl, v) -> ["--setenv"; lbl; v]) (get_setenv ())
  in
  let unsetenv =
    List.concat_map (fun lbl -> ["--unsetenv"; lbl]) conf_unsetenv#get
  in
  let network = if network then [] else ["--unshare-net"] in
  List.concat
    [
      ["--new-session"];
      network;
      setenv;
      unsetenv;
      mount_args ~rw ~ro;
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

(* bwrap reads every argument before the program as one of its options. *)
let bwrap_program ~pos ~rw ~ro ~network (program, args) =
  if String.starts_with ~prefix:"-" program then
    Runtime_error.raise ~pos
      ~message:
        (Printf.sprintf "Program %S cannot be sandboxed: it starts with `-`."
           program)
      "invalid";
  let binary = binary ~pos () in
  (binary, bwrap_args ~rw ~ro ~network () @ (program :: args))

let command ~pos ?(rw = conf_rw#get) ?(ro = conf_ro#get)
    ?(network = conf_network#get) command =
  if not conf_sandbox#get then command
  else (
    let command =
      match command with
        | `Shell cmd -> `Shell (bwrap_cmd ~pos ~rw ~ro ~network cmd)
        | `Program program ->
            `Program (bwrap_program ~pos ~rw ~ro ~network program)
    in
    log#debug "Command: %s" (Process_handler.describe command);
    command)
