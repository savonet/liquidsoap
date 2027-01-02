(* liquidsoap-package-file ADDRESS DIRECTORY

   ADDRESS is the absolute path of a directory: a relative one would designate
   another directory when liquidsoap is started elsewhere. It is linked, so that
   changes made there are seen without installing again. *)

let fail fmt =
  Printf.ksprintf
    (fun message ->
      prerr_endline message;
      exit 1)
    fmt

let () =
  match Sys.argv with
    | [| _; source; _ |] when Filename.is_relative source ->
        fail "%s is not an absolute path." source
    | [| _; source; _ |]
      when not (Sys.file_exists source && Sys.is_directory source) ->
        fail "%s is not a directory." source
    | [| _; source; dir |] ->
        Unix.rmdir dir;
        Unix.symlink ~to_dir:true source dir;
        print_endline source
    | _ -> fail "Usage: liquidsoap-package-file SOURCE DIRECTORY"
