let auto_install =
  ref
    (match Sys.getenv_opt "LIQ_AUTO_INSTALL_PACKAGES" with
      | Some ("true" | "1") -> true
      | _ -> false)

let script = ref None
let set_script filename = script := Some filename

type t = { protocol : string; address : string }

let to_string { protocol; address } = protocol ^ ":" ^ address
let directive package = Printf.sprintf "%%package \"%s\"" (to_string package)

let is_protocol_char = function
  | 'a' .. 'z' | '0' .. '9' | '-' | '+' -> true
  | _ -> false

let parse name =
  match String.index_opt name ':' with
    | Some n
      when 0 < n
           && n < String.length name - 1
           && String.for_all is_protocol_char (String.sub name 0 n)
           (* A command would take it as an option. *)
           && name.[n + 1] <> '-' ->
        {
          protocol = String.sub name 0 n;
          address = String.sub name (n + 1) (String.length name - n - 1);
        }
    | _ ->
        Printf.ksprintf failwith
          "Invalid package %S: expected \"protocol:address\", e.g. \
           \"git:github.com/user/repository@v1.0.0\"."
          name

let packages_dir () =
  match (Sys.getenv_opt "LIQ_PACKAGES_DIR", !script) with
    | Some dir, _ when dir <> "" -> dir
    | _, Some script -> Filename.concat (Filename.dirname script) "liq_packages"
    | _, None -> "liq_packages"

(* The hash tells addresses apart, the rest is there for people to read. *)
let directory_name address =
  let readable =
    String.map
      (function
        | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '.' | '-') as c -> c
        | _ -> '_')
      address
  in
  let readable = String.sub readable 0 (min 80 (String.length readable)) in
  Printf.sprintf "%s-%s" readable Digest.BLAKE128.(to_hex (string address))

let protocol_dir { protocol; _ } = Filename.concat (packages_dir ()) protocol

let directory package =
  Filename.concat (protocol_dir package) (directory_name package.address)

let main_script dir = Filename.concat dir "main.liq"

let is_executable filename =
  try
    Unix.access filename [Unix.X_OK];
    not (Sys.is_directory filename)
  with Unix.Unix_error _ | Sys_error _ -> false

(* Relative entries of the path are skipped: a command must not come from
   whichever directory liquidsoap is started in. *)
let find_command protocol =
  let name =
    "liquidsoap-package-" ^ protocol ^ if Sys.win32 then ".exe" else ""
  in
  let path =
    Option.value ~default:"" (Sys.getenv_opt "PATH")
    |> String.split_on_char (if Sys.win32 then ';' else ':')
    |> List.filter (fun dir -> dir <> "" && not (Filename.is_relative dir))
  in
  match
    path @ [Filename.dirname Sys.executable_name]
    |> List.map (fun dir -> Filename.concat dir name)
    |> List.find_opt is_executable
  with
    | Some command -> command
    | None ->
        Printf.ksprintf failwith
          "Packages in \"%s:\" need the command %s, which was not found."
          protocol name

(* Links are removed, never followed: a package may link to anything. *)
let rec remove path =
  match (Unix.lstat path).st_kind with
    | Unix.S_DIR ->
        Array.iter
          (fun name -> remove (Filename.concat path name))
          (Sys.readdir path);
        Unix.rmdir path
    | _ -> Unix.unlink path
    | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ()

let rec make_directory dir =
  if not (Sys.file_exists dir) then (
    make_directory (Filename.dirname dir);
    try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

(* Returns the pinned package, as printed by the command. *)
let run_command ~dir { protocol; address } =
  let command = find_command protocol in
  let output, stdout = Unix.pipe ~cloexec:true () in
  let pid =
    Fun.protect
      ~finally:(fun () -> Unix.close stdout)
      (fun () ->
        Unix.create_process command
          [| command; address; dir |]
          Unix.stdin stdout Unix.stderr)
  in
  let output = Unix.in_channel_of_descr output in
  let pinned =
    Fun.protect
      ~finally:(fun () -> close_in output)
      (fun () -> String.trim (In_channel.input_all output))
  in
  match snd (Unix.waitpid [] pid) with
    | Unix.WEXITED 0 when pinned <> "" && not (String.contains pinned '\n') ->
        { protocol; address = pinned }
    | Unix.WEXITED 0 ->
        Printf.ksprintf failwith "%s did not print one package address."
          (Filename.basename command)
    | _ ->
        Printf.ksprintf failwith "Could not install package %s:%s." protocol
          address

(* The package only gets its final name once complete, so that an interrupted
   install is never mistaken for a package. *)
let move_into_place ~package dir =
  let target = directory package in
  if not (Sys.file_exists (main_script target)) then (
    try Unix.rename dir target
    with Unix.Unix_error _ when Sys.file_exists (main_script target) ->
      (* Another liquidsoap has just installed it. *)
      ())

(* [accept] sees the pinned package before anything is installed. *)
let fetch ~accept package =
  Printf.eprintf "Installing package %s...\n%!" (to_string package);
  try
    make_directory (protocol_dir package);
    let dir =
      Filename.temp_dir ~temp_dir:(protocol_dir package) ~perms:0o755
        ".install-" ""
    in
    Fun.protect
      ~finally:(fun () -> try remove dir with _ -> ())
      (fun () ->
        let pinned = run_command ~dir package in
        accept pinned;
        if not (Sys.file_exists (main_script dir)) then
          Printf.ksprintf failwith "Package %s has no main.liq."
            (to_string package);
        move_into_place ~package:pinned dir;
        pinned)
  with (Unix.Unix_error _ | Sys_error _) as exn ->
    Printf.ksprintf failwith
      "Could not install package %s in %s: %s. Set LIQ_PACKAGES_DIR to install \
       packages in another directory."
      (to_string package) (packages_dir ()) (Printexc.to_string exn)

let add name = directive (fetch ~accept:ignore (parse name))

let check_pinned package pinned =
  if pinned <> package then
    Printf.ksprintf failwith
      "Package %s does not say exactly what to install. Use: %s"
      (to_string package) (directive pinned)

let install_hint () =
  match !script with
    | Some script ->
        Printf.sprintf "Run: liquidsoap --install-packages %s" script
    | None -> "Use --auto-install-packages to install it."

let package_script name =
  let package = parse name in
  let filename = main_script (directory package) in
  if not (Sys.file_exists filename) then
    if !auto_install then ignore (fetch ~accept:(check_pinned package) package)
    else
      Printf.ksprintf failwith "Package %s is not installed. %s"
        (to_string package) (install_hint ());
  filename

let () = Hooks.implement Hooks.package_script package_script
