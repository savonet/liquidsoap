open Package_files

(* Set by what installs packages. Loading a script never does. *)
let installing = ref false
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
           (* Addresses are printed, and these can drive a terminal. *)
           && (not (String.exists (fun c -> c < ' ' || c = '\127') name))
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
    try
      Unix.mkdir dir perms;
      Unix.chmod dir perms
    with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

let is_shared () = Sys.getenv_opt "LIQ_CACHE_USER_DIR" <> None

(* Another user can run the script, whatever the umask of this one. *)
let rec share path =
  if is_shared () then (
    match Unix.lstat path with
      | { Unix.st_kind = Unix.S_DIR; st_perm; _ } ->
          Unix.chmod path (st_perm lor 0o755);
          Array.iter
            (fun name -> share (Filename.concat path name))
            (Sys.readdir path)
      | { Unix.st_kind = Unix.S_REG; st_perm; _ } ->
          Unix.chmod path (st_perm lor 0o444)
      | _ -> ())

let create_store store =
  let perms = if is_shared () then 0o755 else !Cache.user_dir_perms in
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
   content, which a script may be reading: it stays unless [replace] is set. *)
let move_into_place ~replace ~temporary ~store ~resolved dir =
  let installed = Filename.concat store (store_id resolved) in
  let is_installed = has_main_script installed in
  if replace || not (is_installed && resolved.Lock.checksum <> None) then (
    let old = Filename.concat temporary "old" in
    if Sys.file_exists installed then Unix.rename installed old;
    try Unix.rename dir installed
    with exn ->
      if Sys.file_exists old then Unix.rename old installed;
      raise exn)

(* [accept] sees what the command installed, and returns what to store it as. *)
let fetch ?(replace = false) ~accept package =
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
          share dir;
          move_into_place ~replace ~temporary ~store ~resolved dir;
          resolved))

let fetch_locked ~package locked =
  let accept { Lock.checksum; _ } =
    (match locked.Lock.checksum with
      | Some expected when checksum <> Some expected ->
          Printf.ksprintf failwith
            "Package %s is not the expected one: its checksum is %s, and \
             liq_lock.json has %s. To use it, add the package again with \
             --add-package."
            package
            (Option.value ~default:"missing" checksum)
            expected
      | _ -> ());
    locked
  in
  ignore (fetch ~accept (parse locked.Lock.url))

(* Returns the package to load, installed if need be. *)
let install src =
  let dir = script_dir () in
  let not_installed () =
    Printf.ksprintf failwith
      "Package %s is not installed. Run liquidsoap --install-packages%s." src
      (if dir = Filename.current_dir_name then "" else " in " ^ dir)
  in
  let resolved =
    match Lock.find ~dir src with
      | _ when !installing ->
          exclusively (fun () ->
              match Lock.find ~dir src with
                | Some locked ->
                    if installed_dir locked = None then
                      fetch_locked ~package:src locked;
                    locked
                | None ->
                    let resolved = fetch ~accept:Fun.id (parse src) in
                    Lock.add ~dir src resolved;
                    resolved)
      | Some locked -> locked
      | None -> not_installed ()
  in
  match installed_dir resolved with Some dir -> dir | None -> not_installed ()

(* Who loads a package: the script, or a package in this directory. *)
type owner = [ `Script | `Package of string ]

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
  if !installing then
    exclusively (fun () ->
        Lock.add ~dir:(script_dir ()) src { Lock.url = src; checksum = None });
  dir

let is_local src = (parse src).protocol = "file"

(* [%package "foo"] defines the variable [foo]. *)
let is_valid_name name =
  let is_valid = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
    | _ -> false
  in
  let starts_with_digit = name <> "" && name.[0] >= '0' && name.[0] <= '9' in
  name <> "" && (not starts_with_digit) && String.for_all is_valid name

let check_name name =
  if not (is_valid_name name) then
    Printf.ksprintf failwith
      "Invalid package name %S: a name declared in liq_pkg.json is expected, \
       made of letters, digits and \"_\"."
      name

(* Returns what [%package] designates in a file of [owner]. *)
let find ~owner name =
  check_name name;
  let dir = owner_dir owner in
  match List.assoc_opt name (Info.packages (Info.load dir)) with
    | Some dependency -> dependency
    | None ->
        Printf.ksprintf failwith "Package %S is not declared in %s." name
          (Info.path dir)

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

(* Includes are expanded without end when packages load each other. *)
let check_loop ~packages ~name dir =
  let script = Unix.realpath (main_script dir) in
  if List.exists (fun package -> Unix.realpath package = script) packages then
    Printf.ksprintf failwith
      "Package %s cannot be loaded here: it loads the package that needs it."
      name

let used = ref []

let load ~owner { Info.src; _ } =
  if is_local src then local_dir ~owner src else install src

let package_script ~packages name =
  let owner =
    match packages with
      | [] -> `Script
      | script :: _ -> `Package (Filename.dirname script)
  in
  let dependency = find ~owner name in
  let dir = load ~owner dependency in
  if owner = `Script then used := name :: !used;
  check_loop ~packages ~name dir;
  if not dependency.Info.skip_compatibility_check then
    check_compatibility ~owner ~name dir;
  main_script dir

let directive name = Printf.sprintf "%%package \"%s\"" name

let install_all ~load:load_directive =
  let dir = script_dir () in
  if not (Sys.file_exists (Info.path dir)) then
    failwith "There is no liq_pkg.json in this directory.";
  installing := true;
  List.iter
    (fun (name, dependency) ->
      ignore (load ~owner:`Script dependency);
      (* Installs the packages that it needs. *)
      load_directive (directive name))
    (Info.packages (Info.load dir))

(* A package chooses its name, which must not replace another package. Another
   version of the same one is expected to. *)
let own_name ~dir ~src package =
  let fail reason =
    Printf.ksprintf failwith
      "%s Choose a name with: liquidsoap --add-package NAME \"%s\"" reason src
  in
  let repository src = List.hd (String.split_on_char '#' src) in
  match Info.name package with
    | None -> fail (Printf.sprintf "Package %s has no name." src)
    | Some name when not (is_valid_name name) ->
        fail
          (Printf.sprintf
             "Package %s calls itself %S. A name is made of letters, digits \
              and \"_\"."
             src name)
    | Some name -> (
        match List.assoc_opt name (Info.packages (Info.load dir)) with
          | Some declared when repository declared.Info.src <> repository src ->
              fail
                (Printf.sprintf "%s already declares %S, from %s."
                   (Info.path dir) name declared.Info.src)
          | _ -> name)

let add ?name ~load src =
  Option.iter check_name name;
  installing := true;
  let dir = script_dir () in
  exclusively (fun () ->
      restore_on_failure
        [Info.path dir; Lock.path dir]
        (fun () ->
          let package_dir =
            if is_local src then local_dir ~owner:`Script src
            else (
              let resolved = fetch ~replace:true ~accept:Fun.id (parse src) in
              Lock.add ~dir src resolved;
              Option.get (installed_dir resolved))
          in
          let package = Info.load package_dir in
          let name =
            match name with
              | Some name -> name
              | None -> own_name ~dir ~src package
          in
          Info.declare ~dir ~name src;
          List.iter (Printf.eprintf "%s\n%!") (Info.summary package);
          load (directive name);
          if not (is_local src) then
            Printf.eprintf "Installed in %s\n%!" package_dir;
          directive name))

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
        (* Renamed first: what an interruption leaves is not a package. *)
        List.iter
          (fun package ->
            let removed = Filename.temp_dir ~temp_dir:store ".install-" "" in
            Unix.rename package (Filename.concat removed "package");
            remove removed)
          packages;
        packages)

let unused () =
  Info.packages (Info.load (script_dir ()))
  |> List.map fst
  |> List.filter (fun name -> not (List.mem name !used))

let () = Hooks.implement Hooks.package_script package_script
