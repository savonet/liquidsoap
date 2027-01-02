(* [complete DIRECTORY...]: each test program has a rule that runs it. *)
let read file = In_channel.with_open_bin file In_channel.input_all

let contains text part =
  let length = String.length part in
  let rec search index =
    index + length <= String.length text
    && (String.sub text index length = part || search (index + 1))
  in
  search 0

let tests directory =
  let rules = read (Filename.concat directory "dune") in
  let tests =
    List.filter
      (fun file -> Filename.check_suffix file ".ml")
      (Array.to_list (Sys.readdir directory))
  in
  List.iter
    (fun file ->
      let program = Filename.chop_suffix file ".ml" ^ ".exe" in
      if not (contains rules ("(run ./" ^ program)) then (
        Printf.eprintf "no rule runs %s/%s\n" directory program;
        exit 1))
    tests;
  List.length tests

let () =
  let directories = List.tl (Array.to_list Sys.argv) in
  let count = List.fold_left (fun sum d -> sum + tests d) 0 directories in
  if count = 0 then (
    prerr_endline "no test";
    exit 1);
  Printf.printf "%d test programs\n" count
