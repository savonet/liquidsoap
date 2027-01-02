(* liquidsoap-package-file ADDRESS DIRECTORY

   ADDRESS is a directory. It is linked, so that changes made there are seen
   without installing again. *)

let rec copy source target =
  if Sys.is_directory source then (
    if not (Sys.file_exists target) then Sys.mkdir target 0o755;
    Array.iter
      (fun name ->
        copy (Filename.concat source name) (Filename.concat target name))
      (Sys.readdir source))
  else
    In_channel.with_open_bin source (fun input ->
        Out_channel.with_open_bin target (fun output ->
            Out_channel.output_string output (In_channel.input_all input)))

(* Windows only lets some users create links. *)
let link source target =
  if Unix.has_symlink () then (
    Unix.rmdir target;
    Unix.symlink ~to_dir:true source target)
  else copy source target

let () =
  match Sys.argv with
    | [| _; address; dir |]
      when Sys.file_exists address && Sys.is_directory address ->
        let address =
          if Filename.is_relative address then Unix.realpath address
          else address
        in
        link address dir;
        print_endline address
    | [| _; address; _ |] ->
        Printf.eprintf "%s is not a directory.\n" address;
        exit 1
    | _ ->
        prerr_endline "Usage: liquidsoap-package-file SOURCE DIRECTORY";
        exit 1
