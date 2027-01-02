(* Fails the installation of a package whose C library was not found. *)
let () =
  let name = Sys.argv.(1) in
  let status = String.trim (input_line stdin) in
  if status <> "yes" then (
    Printf.eprintf
      "Cannot install %s, C library available: %s\n\
       Set LIQUIDSOAP_INSTALL_NO_OPTIONAL_FAIL=true to install an empty package.\n"
      name status;
    exit 1)
