let unquote value =
  let quoted quote =
    match String.index_from_opt value 1 quote with
      | Some last -> String.sub value 1 (last - 1)
      | None -> value
  in
  match value with
    | "" -> value
    | _ when value.[0] = '"' || value.[0] = '\'' -> quoted value.[0]
    | _ -> (
        match Re.Pcre.split ~rex:(Re.Pcre.regexp "\\s#") value with
          | value :: _ -> String.trim value
          | [] -> value)

let parse_line line =
  let line = String.trim line in
  let line =
    if String.starts_with ~prefix:"export " line then
      String.trim (String.sub line 7 (String.length line - 7))
    else line
  in
  match String.index_opt line '=' with
    | Some n when n > 0 && line.[0] <> '#' ->
        let value = String.sub line (n + 1) (String.length line - n - 1) in
        Some (String.trim (String.sub line 0 n), unquote (String.trim value))
    | _ -> None

let set (name, value) =
  let is_new = Sys.getenv_opt name = None in
  if is_new then Unix.putenv name value;
  is_new

let load dir =
  let path = Filename.concat dir ".env" in
  if Sys.file_exists path then
    In_channel.with_open_bin path In_channel.input_all
    |> String.split_on_char '\n' |> List.filter_map parse_line
    |> List.filter set |> List.map fst
  else []
