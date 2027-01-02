(* liquidsoap-package-file ADDRESS DIRECTORY

   ADDRESS is the absolute path of a directory: a relative one would designate
   another directory when liquidsoap is started elsewhere. It is linked, so that
   changes made there are seen without installing again. Windows only lets some
   users create links, so it is copied there. *)

let fail fmt =
  Printf.ksprintf
    (fun message ->
      prerr_endline message;
      exit 1)
    fmt

let rec copy source target =
  if Sys.is_directory source then (
    if not (Sys.file_exists target) then Sys.mkdir target 0o755;
    Array.iter
      (fun name ->
        copy (Filename.concat source name) (Filename.concat target name))
      (Sys.readdir source))
  else
    In_channel.with_open_bin source In_channel.input_all |> fun content ->
    Out_channel.with_open_bin target (fun oc ->
        Out_channel.output_string oc content)

let () =
  match Sys.argv with
    | [| _; source; _ |] when Filename.is_relative source ->
        fail "%s is not an absolute path." source
    | [| _; source; _ |]
      when not (Sys.file_exists source && Sys.is_directory source) ->
        fail "%s is not a directory." source
    | [| _; source; dir |] ->
        if Sys.win32 then copy source dir
        else (
          Unix.rmdir dir;
          Unix.symlink ~to_dir:true source dir);
        print_endline source
    | _ -> fail "Usage: liquidsoap-package-file SOURCE DIRECTORY"
