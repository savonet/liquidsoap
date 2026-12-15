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

(* Run through the shell of [Unix.open_process_full], as [process.run] does, the
   test binary itself re-executed in a mode that prints its arguments. *)
let echo_argv_flag = "--echo-argv"

let shell_round_trip =
  List.map fst win32_expected
  @ [
      "a\nb";
      "$(echo x)";
      "`echo x`";
      "'";
      "''";
      "-n";
      "*";
      "~";
      "a  b";
      "\\";
      "\xc3\xa9";
    ]

let shell_round_trip =
  if Sys.win32 then
    List.filter (fun s -> not (String.contains s '\n')) shell_round_trip
  else shell_round_trip

let echo_argv () =
  Array.iteri
    (fun i arg ->
      if i > 1 then (
        print_string arg;
        print_char '\000'))
    Sys.argv;
  exit 0

let run_shell cmd =
  let ((stdout, stdin, stderr) as p) =
    Unix.open_process_full cmd (Unix.environment ())
  in
  close_out stdin;
  let output = In_channel.input_all stdout in
  let error = In_channel.input_all stderr in
  match Unix.close_process_full p with
    | Unix.WEXITED 0 -> output
    | _ -> failwith (Printf.sprintf "%s failed: %s" cmd error)

let check_shell_round_trip () =
  let cmd =
    String.concat " "
      (Shell_quote.argument Sys.executable_name
      :: echo_argv_flag
      :: List.map Shell_quote.argument shell_round_trip)
  in
  let received =
    match List.rev (String.split_on_char '\000' (run_shell cmd)) with
      | "" :: args -> List.rev args
      | _ -> failwith (Printf.sprintf "%s: output not NUL-terminated" cmd)
  in
  if List.length received <> List.length shell_round_trip then
    failwith
      (Printf.sprintf "%s: expected %d arguments, got %d" cmd
         (List.length shell_round_trip)
         (List.length received));
  List.iter2
    (fun input arg ->
      if input <> arg then
        failwith (Printf.sprintf "shell round trip of %S gave %S" input arg);
      incr checked)
    shell_round_trip received

let () =
  if Array.length Sys.argv > 1 && Sys.argv.(1) = echo_argv_flag then
    echo_argv ();
  List.iter check_win32 win32_expected;
  List.iter check_win32_unquotable win32_unquotable;
  List.iter check_posix (List.map fst win32_expected);
  check_shell_round_trip ();
  let expected_count =
    (2 * List.length win32_expected)
    + List.length win32_unquotable
    + List.length shell_round_trip
  in
  assert (!checked = expected_count);
  Printf.printf "%d process.quote checks passed\n" !checked
