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
   request for a password. The user can have another default hash. *)
let settings = ["GIT_TERMINAL_PROMPT=0"; "GIT_DEFAULT_HASH=sha1"]

let environment =
  Unix.environment () |> Array.to_list
  |> List.filter (fun binding ->
      not
        (List.exists
           (fun name -> String.starts_with ~prefix:(name ^ "=") binding)
           ("GIT_TERMINAL_PROMPT" :: "GIT_DEFAULT_HASH" :: repository_variables)))
  |> List.append settings |> Array.of_list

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

type address = {
  location : string;
  revision : string;
  path : string option;
  commit : string option;
}

(* git cannot fetch a SHA-256 repository into the SHA-1 one created here. *)
let is_commit s =
  String.length s = 40
  && String.for_all (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false) s

let parse_option option =
  match String.index_opt option '=' with
    | Some n when n < String.length option - 1 ->
        ( String.sub option 0 n,
          String.sub option (n + 1) (String.length option - n - 1) )
    | _ -> fail "Invalid option %S: expected KEY=VALUE." option

(* Full names, because a tag and a branch can have the same one. *)
let parse_revision = function
  | "tag", tag -> Some ("refs/tags/" ^ tag)
  | "branch", branch -> Some ("refs/heads/" ^ branch)
  | "ref", ref -> Some ref
  | "commit", commit when is_commit commit -> Some commit
  | "commit", commit ->
      fail "%S is not a full commit hash, in lowercase." commit
  | "path", _ -> None
  | key, _ ->
      fail "Unknown option %S: expected tag, branch, commit, ref or path." key

let parse address =
  let location, options =
    match String.index_opt address '#' with
      | None -> (address, [])
      | Some n ->
          ( String.sub address 0 n,
            String.sub address (n + 1) (String.length address - n - 1)
            |> String.split_on_char '&' |> List.map parse_option )
  in
  let revision =
    match List.filter_map parse_revision options with
      | [] -> "HEAD"
      | [revision] -> revision
      | _ -> fail "Only one of tag, branch, commit and ref can be used."
  in
  {
    location;
    revision;
    path = List.assoc_opt "path" options;
    commit = List.assoc_opt "commit" options;
  }

let fetch ~url ~dir { revision; path; _ } =
  git ~dir ["init"; "-q"];
  git ~dir ["fetch"; "-q"; "--depth"; "1"; "--"; url; revision];
  match path with
    | None -> git ~dir ["checkout"; "-q"; "--detach"; "FETCH_HEAD"]
    | Some path ->
        (* Writes the content of the path at the root. *)
        git ~dir ["read-tree"; "--reset"; "-u"; "FETCH_HEAD:" ^ path]

let json_string s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (function
      | ('"' | '\\') as c ->
          Buffer.add_char b '\\';
          Buffer.add_char b c
      | '\000' .. '\031' as c -> Printf.bprintf b "\\u%04x" (Char.code c)
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

let run ~protocol ~url =
  match Sys.argv with
    | [| _; argument; dir |] -> (
        let address = parse argument in
        match url address.location with
          | Error message -> fail "%s" message
          | Ok url ->
              fetch ~url ~dir address;
              let commit = fetched_commit ~dir in
              if Option.value ~default:commit address.commit <> commit then
                fail "Commit %s was fetched instead." commit;
              Printf.printf "{\"url\": %s, \"checksum\": %s}\n"
                (json_string
                   (Printf.sprintf "%s:%s#commit=%s%s" protocol address.location
                      commit
                      (match address.path with
                        | None -> ""
                        | Some path -> "&path=" ^ path)))
                (json_string commit))
    | _ ->
        fail "Usage: %s LOCATION[#KEY=VALUE&...] DIRECTORY"
          (Filename.basename Sys.argv.(0))
