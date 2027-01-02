open Package_files

let install_mode : [ `Never | `Locked | `Always ] ref = ref `Never

(* Read late, since [.env] can set the variable. *)
let current_install_mode () =
  match (!install_mode, Sys.getenv_opt "LIQ_AUTO_INSTALL_PACKAGES") with
    | `Never, Some ("true" | "1") -> `Locked
    | mode, _ -> mode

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

(* Identifies a pinned package in a store. *)
let store_id { protocol; address } = protocol ^ "_" ^ directory_name address
let main_script dir = Filename.concat dir "main.liq"

let installed_dir id =
  List.map (fun store -> Filename.concat store id) (stores ())
  |> List.find_opt (fun dir -> Sys.file_exists (main_script dir))

let package_dir id =
  match installed_dir id with
    | Some dir -> dir
    | None -> Filename.concat (user_store ()) id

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
    | _ -> Unix.unlink path
    | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ()

let rec make_directory ~perms dir =
  if not (Sys.file_exists dir) then (
    make_directory ~perms (Filename.dirname dir);
    try Unix.mkdir dir perms with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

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
let move_into_place ~replace ~old ~store ~id dir =
  let installed = Filename.concat store id in
  let is_installed () = Sys.file_exists (main_script installed) in
  if replace then (
    try Unix.rename installed old
    with Unix.Unix_error (Unix.ENOENT, _, _) -> ());
  if not (is_installed ()) then (
    try Unix.rename dir installed
    with Unix.Unix_error _ when is_installed () ->
      (* Another liquidsoap has just installed it. *)
      ())

(* [accept] sees the pinned package before anything is installed. [replace] is
   for the protocols whose addresses can change content. *)
let fetch ?(replace = false) ~accept package =
  Printf.eprintf "Installing package %s...\n%!" (to_string package);
  let store = user_store () in
  try
    make_directory ~perms:!Cache.user_dir_perms (Filename.dirname store);
    (* Another user can run the script. *)
    make_directory ~perms:0o755 store;
    let temporary = Filename.temp_dir ~temp_dir:store ".install-" "" in
    Fun.protect
      ~finally:(fun () -> try remove temporary with _ -> ())
      (fun () ->
        let dir = Filename.concat temporary "package" in
        Unix.mkdir dir 0o755;
        let pinned = run_command ~dir package in
        accept pinned;
        if not (Sys.file_exists (main_script dir)) then
          Printf.ksprintf failwith "Package %s has no main.liq."
            (to_string package);
        move_into_place ~replace
          ~old:(Filename.concat temporary "old")
          ~store ~id:(store_id pinned) dir;
        pinned)
  with (Unix.Unix_error _ | Sys_error _) as exn ->
    Printf.ksprintf failwith
      "Could not install package %s in %s: %s. Set LIQ_CACHE_USER_DIR to use \
       another directory."
      (to_string package) store (Printexc.to_string exn)

let is_installed package = installed_dir (store_id package) <> None

let lock package pinned =
  Lock.add ~dir:(script_dir ()) (to_string package) (to_string pinned)

let locked package =
  Option.map parse (Lock.find ~dir:(script_dir ()) (to_string package))

let install_command () =
  Printf.sprintf "liquidsoap --install-packages %s"
    (Option.value ~default:"script.liq" !script)

let fetch_exactly package =
  ignore
    (fetch package ~accept:(fun pinned ->
         if pinned <> package then
           Printf.ksprintf failwith
             "Package %s is not locked, and now designates %s. To use it, run: \
              %s"
             (to_string package) (to_string pinned) (install_command ())))

(* Returns the pinned package to load, installed if need be. *)
let install package =
  let locked = locked package in
  let known = Option.value ~default:package locked in
  match current_install_mode () with
    | `Never when is_installed known -> known
    | `Never ->
        Printf.ksprintf failwith "Package %s is not installed. Run: %s"
          (to_string package) (install_command ())
    | `Locked ->
        if not (is_installed known) then fetch_exactly known;
        known
    | `Always ->
        let pinned =
          if is_installed known then known
          else if locked = None then fetch ~accept:ignore package
          else (
            fetch_exactly known;
            known)
        in
        lock package pinned;
        pinned

(* Who loads a package: the script, or a package of the store. *)
type owner = [ `Script | `Package of string ]

(* Without a file, code comes from the command line. *)
let owner_of_file file : owner =
  let file = if file = "" then file else FilePath.reduce file in
  let id_in store =
    let store = FilePath.reduce store ^ Filename.dir_sep in
    if String.starts_with ~prefix:store file then (
      let start = String.length store in
      Option.map
        (fun stop -> String.sub file start (stop - start))
        (String.index_from_opt file start Filename.dir_sep.[0]))
    else None
  in
  match List.find_map id_in (stores ()) with
    | Some id -> `Package id
    | None -> `Script

let owner_dir = function
  | `Script -> script_dir ()
  | `Package id -> package_dir id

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
    { Info.src = name; skip_compatibility_check = false }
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
let check_compatibility ~owner ~name pinned =
  match Info.unsupported (Info.load (package_dir (store_id pinned))) with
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

(* The packages that each package of the store loads. *)
let loads : (string, string) Hashtbl.t = Hashtbl.create 10

(* Includes are expanded without end when packages load each other. *)
let check_loop ~owner ~name pinned =
  match owner with
    | `Script -> ()
    | `Package id ->
        let target = store_id pinned in
        let rec reaches seen current =
          current = id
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
        if not (List.mem target (Hashtbl.find_all loads id)) then
          Hashtbl.add loads id target

let used = ref []

let package_script ~file name =
  let owner = owner_of_file file in
  let { Info.src; skip_compatibility_check } = find ~owner name in
  let pinned = install (parse src) in
  if owner = `Script && name <> src then used := name :: !used;
  check_loop ~owner ~name pinned;
  if not skip_compatibility_check then check_compatibility ~owner ~name pinned;
  main_script (package_dir (store_id pinned))

let add ?name ~load src =
  Option.iter check_name name;
  let package = parse src in
  let dir = script_dir () in
  let directive =
    Printf.sprintf "%%package \"%s\"" (Option.value ~default:src name)
  in
  restore_on_failure
    [Info.path dir; Lock.path dir]
    (fun () ->
      let pinned = fetch ~replace:true ~accept:ignore package in
      let package_dir = package_dir (store_id pinned) in
      lock package pinned;
      Option.iter (fun name -> Info.declare ~dir ~name src) name;
      Option.iter (Printf.eprintf "%s\n%!")
        (Info.summary (Info.load package_dir));
      load directive;
      Printf.eprintf "Installed in %s\n%!" package_dir);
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
  else (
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
