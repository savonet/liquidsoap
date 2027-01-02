(* liquidsoap-package-git ADDRESS DIRECTORY

   ADDRESS is REPOSITORY[//SUBDIRECTORY][@TAG][#COMMIT]. A commit decides what
   is fetched, and the tag is then only there for people to read. *)

let fail fmt =
  Printf.ksprintf
    (fun message ->
      prerr_endline message;
      exit 1)
    fmt

(* Set when called from a git hook, where they designate another repository. *)
let repository_variables =
  [
    "GIT_DIR";
    "GIT_WORK_TREE";
    "GIT_INDEX_FILE";
    "GIT_OBJECT_DIRECTORY";
    "GIT_ALTERNATE_OBJECT_DIRECTORIES";
    "GIT_COMMON_DIR";
    "GIT_PREFIX";
  ]

(* Without a prompt, a repository that does not exist is an error and not a
   request for a password. *)
let environment =
  Unix.environment () |> Array.to_list
  |> List.filter (fun binding ->
      not
        (List.exists
           (fun name -> String.starts_with ~prefix:(name ^ "=") binding)
           ("GIT_TERMINAL_PROMPT" :: repository_variables)))
  |> List.cons "GIT_TERMINAL_PROMPT=0"
  |> Array.of_list

let git ?(stdout = Unix.stderr) ~dir arguments =
  let status =
    try
      let pid =
        Unix.create_process_env "git"
          (Array.of_list ("git" :: "-C" :: dir :: arguments))
          environment Unix.stdin stdout Unix.stderr
      in
      snd (Unix.waitpid [] pid)
    with Unix.Unix_error (Unix.ENOENT, _, _) -> Unix.WEXITED 127
  in
  match status with
    | Unix.WEXITED 0 -> ()
    | Unix.WEXITED 127 -> fail "git is needed to install this package."
    | _ -> fail "git %s failed." (List.hd arguments)

let fetched_commit ~dir =
  let output, stdout = Unix.pipe ~cloexec:true () in
  git ~stdout ~dir ["rev-parse"; "FETCH_HEAD^{commit}"];
  Unix.close stdout;
  input_line (Unix.in_channel_of_descr output)

let is_commit s =
  List.mem (String.length s) [40; 64]
  && String.for_all (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false) s

let find_from s n sub =
  let length = String.length sub in
  let rec find n =
    if String.length s < n + length then None
    else if String.sub s n length = sub then Some n
    else find (n + 1)
  in
  find n

let split_at s n =
  (String.sub s 0 n, Some (String.sub s (n + 1) (String.length s - n - 1)))

let host_start s = match find_from s 0 "://" with Some n -> n + 3 | None -> 0

(* The "@" of a tag comes after the host, unlike the one of "git@host:". *)
let split_tag s =
  match
    Option.bind (find_from s (host_start s) "/") (fun n -> find_from s n "@")
  with
    | Some n -> split_at s n
    | None -> (s, None)

let split_subdirectory s =
  match find_from s (host_start s) "//" with
    | Some n ->
        (String.sub s 0 n, Some (String.sub s (n + 2) (String.length s - n - 2)))
    | None -> (s, None)

let split_commit s =
  match String.rindex_opt s '#' with Some n -> split_at s n | None -> (s, None)

let has_user repository =
  match (String.index_opt repository '@', String.index_opt repository '/') with
    | Some at, Some slash -> at < slash
    | _ -> false

let url repository =
  if find_from repository 0 "://" <> None || has_user repository then repository
  else "https://" ^ repository

let () =
  match Sys.argv with
    | [| _; address; dir |] ->
        let name, commit = split_commit address in
        let location, tag = split_tag name in
        let repository, subdirectory = split_subdirectory location in
        let revision =
          match (commit, tag) with
            | Some commit, _ when is_commit commit -> commit
            | Some commit, _ ->
                fail "%S is not a full commit hash, in lowercase." commit
            | None, Some tag -> tag
            | None, None -> "HEAD"
        in
        git ~dir ["init"; "-q"];
        git ~dir ["fetch"; "-q"; "--depth"; "1"; "--"; url repository; revision];
        (match subdirectory with
          | None -> git ~dir ["checkout"; "-q"; "--detach"; "FETCH_HEAD"]
          | Some subdirectory ->
              (* Writes the content of the subdirectory at the root. *)
              git ~dir
                ["read-tree"; "--reset"; "-u"; "FETCH_HEAD:" ^ subdirectory]);
        Printf.printf "%s#%s\n" name (fetched_commit ~dir)
    | _ ->
        fail
          "Usage: liquidsoap-package-git \
           REPOSITORY[//SUBDIRECTORY][@TAG][#COMMIT] DIRECTORY"
