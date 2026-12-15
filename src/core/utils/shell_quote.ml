exception Unquotable of string

let posix = Filename.quote

(* MSVCRT argv rules: backslashes are literal unless they precede a quote,
   where each pair yields one backslash and an odd one escapes the quote.

   This is [Filename.quote] on Win32, which is not reachable on other hosts. *)
let msvcrt_quote s =
  let b = Buffer.create (String.length s + 2) in
  let add_backslashes n = Buffer.add_string b (String.make n '\\') in
  let rec loop ~backslashes i =
    if i = String.length s then (
      Buffer.add_char b '"';
      add_backslashes backslashes)
    else (
      match s.[i] with
        | '\\' -> loop ~backslashes:(backslashes + 1) (i + 1)
        | '"' ->
            add_backslashes ((2 * backslashes) + 1);
            Buffer.add_char b '"';
            loop ~backslashes:0 (i + 1)
        | c ->
            add_backslashes backslashes;
            Buffer.add_char b c;
            loop ~backslashes:0 (i + 1))
  in
  Buffer.add_char b '"';
  loop ~backslashes:0 0;
  Buffer.contents b

(* Every quote is escaped too, so cmd.exe never enters a quoted region and every
   other caret applies; a caret before each [%] and [:] makes any [%name%] it
   could expand end in [^], which names no variable in practice. *)
let cmd_escape s =
  let b = Buffer.create (2 * String.length s) in
  String.iter
    (function
      | ('\000' | '\n' | '\r') as c ->
          raise
            (Unquotable
               (Printf.sprintf "cmd.exe cannot pass character %C in an argument"
                  c))
      | ('(' | ')' | '!' | '^' | '%' | ':' | '"' | '<' | '>' | '&' | '|') as c
        ->
          Buffer.add_char b '^';
          Buffer.add_char b c
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let win32 s = cmd_escape (msvcrt_quote s)
let argument = if Sys.win32 then win32 else posix
