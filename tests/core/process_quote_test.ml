let win32_expected =
  [
    ("", {|^"^"|});
    ("a b", {|^"a b^"|});
    ({|x" & calc & "|}, {|^"x\^" ^& calc ^& \^"^"|});
    ("a|b", {|^"a^|b^"|});
    ("a^b", {|^"a^^b^"|});
    ("%PATH%", {|^"^%PATH^%^"|});
    ("!PATH!", {|^"^!PATH^!^"|});
    ("a<b>c", {|^"a^<b^>c^"|});
    ("(x)", {|^"^(x^)^"|});
    ({|C:\dir\file|}, {|^"C^:\dir\file^"|});
    ({|dir\|}, {|^"dir^"\|});
    ({|dir\\|}, {|^"dir^"\\|});
    ({|a\"b|}, {|^"a\\\^"b^"|});
  ]

let win32_unquotable = ["a\nb"; "a\rb"; "a\000b"]
let checked = ref 0

let check_win32 (input, expected) =
  let quoted = Shell_quote.win32 input in
  if quoted <> expected then
    failwith
      (Printf.sprintf "win32 quote of %S: expected %S, got %S" input expected
         quoted);
  incr checked

let check_win32_unquotable input =
  match Shell_quote.win32 input with
    | quoted ->
        failwith (Printf.sprintf "win32 quote of %S returned %S" input quoted)
    | exception Shell_quote.Unquotable _ -> incr checked

let check_posix input =
  if Shell_quote.posix input <> Filename.quote input then
    failwith
      (Printf.sprintf "posix quote of %S differs from Filename.quote" input);
  incr checked

let () =
  List.iter check_win32 win32_expected;
  List.iter check_win32_unquotable win32_unquotable;
  List.iter check_posix (List.map fst win32_expected);
  let expected_count =
    (2 * List.length win32_expected) + List.length win32_unquotable
  in
  assert (!checked = expected_count);
  Printf.printf "%d process.quote checks passed\n" !checked
