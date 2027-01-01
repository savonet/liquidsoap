type t = (string * string) list

let max_size = (1 lsl 24) - 1

let valid (key, value) =
  key <> ""
  && String.for_all (fun c -> ' ' <= c && c <= '}' && c <> '=') key
  && String.is_valid_utf_8 value
  && not (String.contains value '\000')

let check comments =
  ignore
    (List.fold_left
       (fun size ((key, value) as comment) ->
         let size = size + 5 + String.length key + String.length value in
         if (not (valid comment)) || size > max_size then
           raise (Contract.Invalid_comment key);
         size)
       1024 comments)

let entries = List.map (fun (key, value) -> key ^ "=" ^ value)

let serialize ~vendor comments =
  let buffer = Buffer.create 1024 in
  let add_length length = Buffer.add_int32_le buffer (Int32.of_int length) in
  let add_string s =
    add_length (String.length s);
    Buffer.add_string buffer s
  in
  add_string vendor;
  add_length (List.length comments);
  List.iter add_string (entries comments);
  Buffer.contents buffer

let split entry =
  Option.map
    (fun index ->
      ( String.sub entry 0 index,
        String.sub entry (index + 1) (String.length entry - index - 1) ))
    (String.index_opt entry '=')

let parse data offset =
  let position = ref offset in
  let remaining () = String.length data - !position in
  let read_length () =
    if remaining () < 4 then None
    else (
      let length = String.get_int32_le data !position in
      position := !position + 4;
      Int32.unsigned_to_int length)
  in
  let read_string () =
    match read_length () with
      | Some length when length <= remaining () ->
          let s = String.sub data !position length in
          position := !position + length;
          Some s
      | _ -> None
  in
  let rec read_entries count comments =
    if count = 0 then comments
    else (
      match read_string () with
        | None -> comments
        | Some entry ->
            read_entries (count - 1)
              (match split entry with
                | None -> comments
                | Some comment -> comment :: comments))
  in
  match read_string () with
    | None -> ("", [])
    | Some vendor ->
        let count = Option.value ~default:0 (read_length ()) in
        (vendor, List.rev (read_entries count []))
