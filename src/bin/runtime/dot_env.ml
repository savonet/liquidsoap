(* A quoted value can span lines. Without a closing quote, the quote is part of
   the value. *)
let line =
  Re.Pcre.regexp ~flags:[`MULTILINE]
    {|^[ \t]*(?:export[ \t]+)?([A-Za-z_][A-Za-z0-9_.-]*)[ \t]*=(?:[ \t]*"((?:[^"\\]|\\[^\n]|\\\n)*)"|[ \t]*'([^']*)'|([^\n]*))|}

let escape = Re.Pcre.regexp {|\\["\\n$]|}
let comment = Re.Pcre.regexp {|[ \t]#[^\n]*|}

let unescape =
  Re.replace escape ~f:(fun group ->
      match (Re.Group.get group 0).[1] with 'n' -> "\n" | c -> String.make 1 c)

let parse content =
  String.split_on_char '\r' content
  |> String.concat "" |> Re.all line
  |> List.map (fun group ->
      let get = Re.Group.get_opt group in
      let value =
        match (get 2, get 3, get 4) with
          | Some value, _, _ -> unescape value
          | _, Some value, _ -> value
          | _, _, value ->
              Option.value ~default:"" value
              |> Re.replace_string comment ~by:""
              |> String.trim
      in
      (Re.Group.get group 1, value))

let loaded = ref []

let set (name, value) =
  let is_new =
    Sys.getenv_opt name = None && not (String.contains value '\000')
  in
  if is_new then (
    Unix.putenv name value;
    loaded := name :: !loaded);
  is_new

let load dir =
  let path = Filename.concat dir ".env" in
  if Sys.file_exists path && not (Sys.is_directory path) then
    In_channel.with_open_bin path In_channel.input_all
    |> parse |> List.filter set |> List.map fst
  else []

let environment () =
  let is_loaded binding =
    List.exists
      (fun name -> String.starts_with ~prefix:(name ^ "=") binding)
      !loaded
  in
  Unix.environment () |> Array.to_list
  |> List.filter (fun binding -> not (is_loaded binding))
  |> Array.of_list
