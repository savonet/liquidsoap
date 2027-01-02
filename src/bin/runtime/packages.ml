open Package_files

(* Read before [.env]: checking a script that comes with one must not be enough
   to install what it asks for. *)
let install_mode : [ `Never | `Locked | `Always ] ref =
  ref
    (match Sys.getenv_opt "LIQ_AUTO_INSTALL_PACKAGES" with
      | Some ("true" | "1") -> `Locked
      | _ -> `Never)

let script = ref None
let set_script filename = script := Some filename

type t = { protocol : string; address : string }

let to_string { protocol; address } = protocol ^ ":" ^ address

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
           \"github:user/repository#tag=v1.0.0\"."
          name

let script_dir () =
  match !script with
    | Some script -> Filename.dirname script
    | None -> Filename.current_dir_name

(* Where packages are looked for. They are installed in the first one. *)
let stores () =
  List.filter_map Cache.location [`User; `System]
  |> List.map (fun dir -> Filename.concat dir "packages")

let user_store () =
  match Cache.location `User with
    | Some dir -> Filename.concat dir "packages"
    | None ->
        failwith "No directory to install packages in. Set LIQ_CACHE_USER_DIR."

(* The hash tells packages apart, the rest is there for people to read. *)
let directory_name ~hashed address =
  let readable =
    String.map
      (function
        | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '.' | '-') as c -> c
        | _ -> '_')
      address
  in
  let readable = String.sub readable 0 (min 80 (String.length readable)) in
  Printf.sprintf "%s-%s" readable Digest.BLAKE128.(to_hex (string hashed))

let main_script dir = Filename.concat dir "main.liq"
let has_main_script dir = Sys.file_exists (main_script dir)

(* A source whose content changes is stored again, beside the previous one. *)
let store_id { Lock.url; checksum } =
  let { protocol; address } = parse url in
  Printf.sprintf "%s_%s" protocol
    (directory_name
       ~hashed:(url ^ "\n" ^ Option.value ~default:"" checksum)
       address)

let installed_dir resolved =
  let id = store_id resolved in
  List.map (fun store -> Filename.concat store id) (stores ())
  |> List.find_opt has_main_script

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
  let binary_dir = Filename.dirname Sys.executable_name in
  let path =
    Option.value ~default:"" (Sys.getenv_opt "PATH")
    |> String.split_on_char (if Sys.win32 then ';' else ':')
    |> List.filter (fun dir -> dir <> "" && not (Filename.is_relative dir))
  in
  match
    path @ [binary_dir; Filename.concat binary_dir "bin"]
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
    | _ ->
        (* Windows does not remove the read-only files of git. *)
        if Sys.win32 then Unix.chmod path 0o600;
        Unix.unlink path
    | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ()

let rec make_directory ~perms dir =
  if not (Sys.file_exists dir) then (
    make_directory ~perms (Filename.dirname dir);
    try Unix.mkdir dir perms with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

let create_store store =
  (* Another user can run the script, unless this is the home of this one. *)
  let perms =
    if Sys.getenv_opt "LIQ_CACHE_USER_DIR" = None then !Cache.user_dir_perms
    else 0o755
  in
  make_directory ~perms (Filename.dirname store);
  make_directory ~perms:0o755 store

let is_exclusive = ref false

(* Packages and the files next to scripts are only changed by one liquidsoap at
   a time. Loading what is installed does not wait. *)
let exclusively fn =
  if !is_exclusive then fn ()
  else (
    let store = user_store () in
    try
      create_store store;
      let lock =
        Unix.openfile
          (Filename.concat store ".lock")
          [Unix.O_RDWR; Unix.O_CREAT; Unix.O_CLOEXEC]
          0o644
      in
      Fun.protect
        ~finally:(fun () ->
          is_exclusive := false;
          Unix.close lock)
        (fun () ->
          (try Unix.lockf lock Unix.F_TLOCK 0
           with Unix.Unix_error ((Unix.EAGAIN | Unix.EACCES), _, _) ->
             prerr_endline "Waiting for another liquidsoap to install packages.";
             Unix.lockf lock Unix.F_LOCK 0);
          is_exclusive := true;
          fn ())
    with (Unix.Unix_error _ | Sys_error _) as exn ->
      Printf.ksprintf failwith
        "Could not change the packages in %s: %s. Set LIQ_CACHE_USER_DIR to \
         use another directory."
        store (Printexc.to_string exn))

(* What a command prints is also what goes in the lock file. *)
let parse_output ~command ~protocol output =
  let fail reason =
    Printf.ksprintf failwith "%s did not print what it installed: %s."
      (Filename.basename command)
      reason
  in
  match Lock.parse (Json.from_string output) with
    | { Lock.url; _ } as resolved
      when String.starts_with ~prefix:(protocol ^ ":") url ->
        ignore (parse url);
        resolved
    | { Lock.url; _ } ->
        fail (Printf.sprintf "%S does not start with \"%s:\"" url protocol)
    | exception Failure message -> fail message
    | exception _ -> fail "this is not valid JSON"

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
  let output =
    Fun.protect
      ~finally:(fun () -> close_in output)
      (fun () -> In_channel.input_all output)
  in
  match snd (Unix.waitpid [] pid) with
    | Unix.WEXITED 0 -> parse_output ~command ~protocol output
    | _ ->
        Printf.ksprintf failwith "Could not install package %s:%s." protocol
          address

(* The package only gets its final name once complete, so that an interrupted
   install is never mistaken for a package. The same checksum is the same
   content, which a script may be reading. *)
let move_into_place ~temporary ~store ~resolved dir =
  let installed = Filename.concat store (store_id resolved) in
  let is_installed = has_main_script installed in
  if not (is_installed && resolved.Lock.checksum <> None) then (
    let old = Filename.concat temporary "old" in
    if Sys.file_exists installed then Unix.rename installed old;
    try Unix.rename dir installed
    with exn ->
      if Sys.file_exists old then Unix.rename old installed;
      raise exn)

(* [accept] sees what the command installed, and returns what to store it as. *)
let fetch ~accept package =
  exclusively (fun () ->
      Printf.eprintf "Installing package %s...\n%!" (to_string package);
      let store = user_store () in
      let temporary = Filename.temp_dir ~temp_dir:store ".install-" "" in
      Fun.protect
        ~finally:(fun () -> try remove temporary with _ -> ())
        (fun () ->
          let dir = Filename.concat temporary "package" in
          Unix.mkdir dir 0o755;
          let resolved = accept (run_command ~dir package) in
          if not (has_main_script dir) then
            Printf.ksprintf failwith "Package %s has no main.liq."
              (to_string package);
          move_into_place ~temporary ~store ~resolved dir;
          resolved))

let install_command () =
  Printf.sprintf "liquidsoap --install-packages %s"
    (Option.value ~default:"script.liq" !script)

let check_checksum ?(hint = "") ~package ~expected_by expected
    { Lock.checksum; _ } =
  if expected <> None && checksum <> expected then
    Printf.ksprintf failwith
      "Package %s is not the expected one: its checksum is %s, and %s has %s.%s"
      package
      (Option.value ~default:"missing" checksum)
      expected_by (Option.get expected) hint

let fetch_locked ~package locked =
  ignore
    (fetch (parse locked.Lock.url) ~accept:(fun resolved ->
         check_checksum ~package ~expected_by:"liq_lock.json"
           ~hint:" To use it, add the package again with --add-package."
           locked.Lock.checksum resolved;
         locked))

(* Returns the package to load, installed if need be. *)
let install ~checksum src =
  let dir = script_dir () in
  let check =
    check_checksum ~package:src ~expected_by:"liq_pkg.json" checksum
  in
  let not_installed () =
    Printf.ksprintf failwith "Package %s is not installed. Run: %s" src
      (install_command ())
  in
  let resolved =
    match (!install_mode, Lock.find ~dir src) with
      | `Never, Some locked when installed_dir locked <> None -> locked
      | `Never, _ -> not_installed ()
      | `Locked, Some locked ->
          if installed_dir locked = None then
            exclusively (fun () ->
                if installed_dir locked = None then
                  fetch_locked ~package:src locked);
          locked
      | `Locked, None ->
          Printf.ksprintf failwith "Package %s is not in liq_lock.json. Run: %s"
            src (install_command ())
      | `Always, _ ->
          exclusively (fun () ->
              match Lock.find ~dir src with
                | Some locked
                  when checksum = None || checksum = locked.Lock.checksum ->
                    if installed_dir locked = None then
                      fetch_locked ~package:src locked;
                    locked
                | _ ->
                    let resolved =
                      fetch (parse src) ~accept:(fun resolved ->
                          check resolved;
                          resolved)
                    in
                    Lock.add ~dir src resolved;
                    resolved)
  in
  check resolved;
  match installed_dir resolved with Some dir -> dir | None -> not_installed ()

(* Who loads a package: the script, or a package in this directory. *)
type owner = [ `Script | `Package of string ]

(* The directories of the packages loaded so far. *)
let loaded = ref []

(* Without a file, code comes from the command line. *)
let owner_of_file file : owner =
  let file = if file = "" then file else FilePath.reduce file in
  let contains dir =
    String.starts_with ~prefix:(FilePath.reduce dir ^ Filename.dir_sep) file
  in
  (* A package can be in the directory of another one. *)
  List.filter contains !loaded
  |> List.sort (fun a b -> compare (String.length b) (String.length a))
  |> function
  | dir :: _ -> `Package dir
  | [] -> `Script

let owner_dir = function `Script -> script_dir () | `Package dir -> dir

(* [file:] is not installed: the package is used where it is. *)
let local_dir ~owner src =
  let { address; _ } = parse src in
  let dir =
    if Filename.is_relative address then
      Filename.concat (owner_dir owner) address
    else address
  in
  if not (has_main_script dir) then
    Printf.ksprintf failwith "Package %s has no main.liq in %s." src dir;
  if !install_mode = `Always then
    exclusively (fun () ->
        Lock.add ~dir:(script_dir ()) src { Lock.url = src; checksum = None });
  dir

let is_local src = (parse src).protocol = "file"

let check_name name =
  let is_valid = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' | '.' -> true
    | _ -> false
  in
  if name = "" || name.[0] = '.' || not (String.for_all is_valid name) then
    Printf.ksprintf failwith
      "Invalid package name %S: only letters, digits, \"_\", \"-\" and \".\" \
       are allowed."
      name

(* Returns what [%package] designates in a file of [owner]. *)
let find ~owner name =
  if String.contains name ':' then
    { Info.src = name; checksum = None; skip_compatibility_check = false }
  else (
    check_name name;
    let dir = owner_dir owner in
    match List.assoc_opt name (Info.packages (Info.load dir)) with
      | Some dependency -> dependency
      | None ->
          Printf.ksprintf failwith "Package %S is not declared in %s." name
            (Info.path dir))

(* Done each time the package is loaded: liquidsoap may have changed since it
   was installed. *)
let check_compatibility ~owner ~name dir =
  match Info.unsupported (Info.load dir) with
    | None -> ()
    | Some versions ->
        let path = Info.path (owner_dir owner) in
        Printf.ksprintf failwith
          "Package %s needs liquidsoap %s. This is liquidsoap %s. %s" name
          versions Configure.version
          (match owner with
            | `Script ->
                Printf.sprintf
                  "To use it anyway, declare it with \
                   \"skipCompatibilityCheck\": true in %s."
                  path
            | `Package _ -> Printf.sprintf "It is needed by %s." path)

(* The packages that each package loads, by directory. *)
let loads : (string, string) Hashtbl.t = Hashtbl.create 10

(* Includes are expanded without end when packages load each other. *)
let check_loop ~owner ~name target =
  match owner with
    | `Script -> ()
    | `Package dir ->
        let dir = FilePath.reduce dir in
        let target = FilePath.reduce target in
        let rec reaches seen current =
          current = dir
          || (not (List.mem current seen))
             && List.exists
                  (reaches (current :: seen))
                  (Hashtbl.find_all loads current)
        in
        if reaches [] target then
          Printf.ksprintf failwith
            "Package %s cannot be loaded here: it loads the package that needs \
             it."
            name;
        if not (List.mem target (Hashtbl.find_all loads dir)) then
          Hashtbl.add loads dir target

let used = ref []

let load ~owner { Info.src; checksum; _ } =
  match is_local src with
    | true when checksum <> None ->
        Printf.ksprintf failwith
          "Package %s cannot have a checksum: its files are used where they \
           are."
          src
    | true -> local_dir ~owner src
    | false -> install ~checksum src

let package_script ~file name =
  let owner = owner_of_file file in
  let dependency = find ~owner name in
  let dir = load ~owner dependency in
  if owner = `Script && name <> dependency.Info.src then used := name :: !used;
  check_loop ~owner ~name dir;
  if not dependency.Info.skip_compatibility_check then
    check_compatibility ~owner ~name dir;
  if not (List.mem dir !loaded) then loaded := dir :: !loaded;
  main_script dir

let add ?name ~load src =
  Option.iter check_name name;
  let dir = script_dir () in
  let directive =
    Printf.sprintf "%%package \"%s\"" (Option.value ~default:src name)
  in
  exclusively (fun () ->
      restore_on_failure
        [Info.path dir; Lock.path dir]
        (fun () ->
          let package_dir, checksum =
            if is_local src then (local_dir ~owner:`Script src, None)
            else (
              let resolved = fetch ~accept:Fun.id (parse src) in
              Lock.add ~dir src resolved;
              (Option.get (installed_dir resolved), resolved.Lock.checksum))
          in
          Option.iter (fun name -> Info.declare ~dir ~name ~checksum src) name;
          Option.iter (Printf.eprintf "%s\n%!")
            (Info.summary (Info.load package_dir));
          load directive;
          if not (is_local src) then
            Printf.eprintf "Installed in %s\n%!" package_dir));
  directive

(* Only what looks like a package is removed: the directory is the user's. *)
let clear () =
  let store = user_store () in
  let is_hash =
    String.for_all (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false)
  in
  let is_package name =
    String.starts_with ~prefix:".install-" name
    ||
      match String.rindex_opt name '-' with
      | Some n ->
          let hash = String.sub name (n + 1) (String.length name - n - 1) in
          String.length hash = 32 && is_hash hash
      | None -> false
  in
  if not (Sys.file_exists store) then []
  else
    exclusively (fun () ->
        let packages =
          Sys.readdir store |> Array.to_list |> List.filter is_package
          |> List.map (Filename.concat store)
        in
        List.iter remove packages;
        packages)

let unused () =
  Info.packages (Info.load (script_dir ()))
  |> List.map fst
  |> List.filter (fun name -> not (List.mem name !used))

let () = Hooks.implement Hooks.package_script package_script
