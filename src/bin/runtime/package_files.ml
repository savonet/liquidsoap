let invalid ~path fmt =
  Printf.ksprintf (fun s -> Printf.ksprintf failwith "%s: %s" path s) fmt

(* Some editors start files with a byte order mark. *)
let read_text path =
  let content = In_channel.with_open_bin path In_channel.input_all in
  let mark = "\xEF\xBB\xBF" in
  if String.starts_with ~prefix:mark content then
    String.sub content 3 (String.length content - 3)
  else content

(* The fields of an object, none if there is no such file. *)
let read path =
  if not (Sys.file_exists path) then []
  else (
    match Json.from_string (read_text path) with
      | `Assoc fields -> fields
      | _ -> invalid ~path "an object is expected."
      | exception Sys_error message -> failwith message
      | exception _ -> invalid ~path "this is not valid JSON.")

(* Renamed into place, so that a script starting meanwhile never reads half a
   file. The file can be a link, and keeps its permissions. *)
let write_string path content =
  try
    let path = if Sys.file_exists path then Unix.realpath path else path in
    let temporary = Printf.sprintf "%s.%d" path (Unix.getpid ()) in
    Out_channel.with_open_bin temporary (fun oc ->
        Out_channel.output_string oc content);
    if Sys.file_exists path then
      Unix.chmod temporary (Unix.stat path).Unix.st_perm;
    Sys.rename temporary path
  with
    | Sys_error message -> failwith message
    | Unix.Unix_error (error, _, _) ->
        Printf.ksprintf failwith "%s: %s" path (Unix.error_message error)

let write path fields =
  write_string path (Json.to_string ~compact:false (`Assoc fields) ^ "\n")

let restore_on_failure paths fn =
  let contents =
    List.map
      (fun path ->
        ( path,
          if Sys.file_exists path then
            Some (In_channel.with_open_bin path In_channel.input_all)
          else None ))
      paths
  in
  let restore (path, content) =
    match content with
      | Some content -> write_string path content
      | None -> if Sys.file_exists path then Sys.remove path
  in
  try fn ()
  with exn ->
    let bt = Printexc.get_raw_backtrace () in
    List.iter restore contents;
    Printexc.raise_with_backtrace exn bt

let object_field ~path fields name =
  match List.assoc_opt name fields with
    | None -> []
    | Some (`Assoc fields) -> fields
    | Some _ -> invalid ~path "%S must be an object." name

(* A field already there keeps its place. *)
let set_field fields name value =
  if List.mem_assoc name fields then
    List.map (fun (n, v) -> (n, if n = name then value else v)) fields
  else fields @ [(name, value)]

module Info = struct
  type bound = { text : string; numbers : int list }

  type dependency = {
    src : string;
    checksum : string option;
    skip_compatibility_check : bool;
  }

  type t = {
    title : string option;
    description : string option;
    version : string option;
    min : bound option;
    max : bound option;
    packages : (string * dependency) list;
  }

  let path dir = Filename.concat dir "liq_pkg.json"

  (* This is printed on a terminal, which control characters can drive. *)
  let printable =
    String.map (function '\000' .. '\031' | '\127' -> ' ' | c -> c)

  let string_field ~path fields name =
    match List.assoc_opt name fields with
      | None -> None
      | Some (`String s) -> Some (printable s)
      | Some _ -> invalid ~path "%S must be a string." name

  let bool_field ~path fields name =
    match List.assoc_opt name fields with
      | None -> false
      | Some (`Bool b) -> b
      | Some _ -> invalid ~path "%S must be true or false." name

  let bound_field ~path fields name =
    string_field ~path fields name
    |> Option.map (fun text ->
        let numbers =
          String.split_on_char '.' text |> List.map int_of_string_opt
        in
        if List.mem None numbers then
          invalid ~path
            "%S must be a version such as \"2.5\" or \"2.5.0\", not %S." name
            text;
        { text; numbers = List.filter_map Fun.id numbers })

  let dependency ~path name = function
    | `String src -> { src; checksum = None; skip_compatibility_check = false }
    | `Assoc fields -> (
        match List.assoc_opt "src" fields with
          | Some (`String src) ->
              {
                src;
                checksum = string_field ~path fields "checksum";
                skip_compatibility_check =
                  bool_field ~path fields "skipCompatibilityCheck";
              }
          | Some _ -> invalid ~path "\"src\" must be a string."
          | None -> invalid ~path "package %S has no \"src\"." name)
    | _ -> invalid ~path "package %S must be a string or an object." name

  let load dir =
    let path = path dir in
    let fields = read path in
    let versions = object_field ~path fields "liquidsoap" in
    {
      title = string_field ~path fields "title";
      description = string_field ~path fields "description";
      version = string_field ~path fields "version";
      min = bound_field ~path versions "min";
      max = bound_field ~path versions "max";
      packages =
        object_field ~path fields "packages"
        |> List.map (fun (name, value) -> (name, dependency ~path name value));
    }

  (* Only the numbers count, so that a development build or a release candidate
     of a version is taken for this version. *)
  let liquidsoap_version = fst (Lang_string.Version.of_string Configure.version)

  (* A version is compared on the numbers that the bound has: 2.6.3 is not above
     2.6. *)
  let compare_to_bound { numbers; _ } =
    List.compare Int.compare
      (List.filteri (fun n _ -> n < List.length numbers) liquidsoap_version)
      numbers

  let unsupported { min; max; _ } =
    match (min, max) with
      | Some min, _ when compare_to_bound min < 0 ->
          Some (min.text ^ " or later")
      | _, Some max when compare_to_bound max > 0 ->
          Some (max.text ^ " or earlier")
      | _ -> None

  let packages { packages; _ } = packages

  let summary { title; version; description; _ } =
    match List.filter_map Fun.id [title; version; description] with
      | [] -> None
      | l -> Some (String.concat " - " l)

  let declare ~dir ~name ~checksum src =
    let path = path dir in
    let fields = read path in
    let packages = object_field ~path fields "packages" in
    let value =
      match List.assoc_opt name packages with
        | Some (`Assoc fields) ->
            let fields = set_field fields "src" (`String src) in
            `Assoc
              (match checksum with
                | Some checksum when List.mem_assoc "checksum" fields ->
                    set_field fields "checksum" (`String checksum)
                | _ -> List.remove_assoc "checksum" fields)
        | _ -> `String src
    in
    write path
      (set_field fields "packages" (`Assoc (set_field packages name value)))
end

module Lock = struct
  type resolved = { url : string; checksum : string option }

  let path dir = Filename.concat dir "liq_lock.json"

  let parse = function
    | `Assoc fields -> (
        let field name =
          match List.assoc_opt name fields with
            | Some (`String s) when s <> "" && Info.printable s = s -> Some s
            | None -> None
            | Some _ -> Printf.ksprintf failwith "invalid %S" name
        in
        match field "url" with
          | Some url -> { url; checksum = field "checksum" }
          | None -> failwith "\"url\" is missing")
    | _ -> failwith "an object is expected"

  let to_json { url; checksum } =
    `Assoc
      (("url", `String url)
      ::
        (match checksum with
        | Some checksum -> [("checksum", `String checksum)]
        | None -> []))

  let load dir =
    let path = path dir in
    object_field ~path (read path) "packages"
    |> List.map (fun (src, value) ->
        match parse value with
          | resolved -> (src, resolved)
          | exception Failure message -> invalid ~path "%S: %s." src message)

  let find ~dir src = List.assoc_opt src (load dir)

  let add ~dir src resolved =
    let packages = load dir in
    if List.assoc_opt src packages <> Some resolved then (
      let packages =
        (src, resolved) :: List.remove_assoc src packages
        |> List.sort compare
        |> List.map (fun (src, resolved) -> (src, to_json resolved))
      in
      write (path dir) [("packages", `Assoc packages)])
end
