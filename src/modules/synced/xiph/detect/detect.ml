(* Asks pkg-config about one library, and writes what was found:
   [detect.exe CONTEXT NAME REQUIREMENT...], a requirement being written as
   pkg-config does: ["vorbis >= 1.3.6"]. *)
module C = Configurator.V1

(* No end of line: dune compares the whole content. *)
let write file content =
  Out_channel.with_open_bin file (fun channel ->
      Out_channel.output_string channel content)

let normalize = String.map (function '.' -> '_' | c -> c)

let split s =
  String.split_on_char ' '
    (String.map (function '\n' | '\r' -> ' ' | c -> c) s)
  |> List.filter (fun s -> s <> "")

let context default =
  normalize (Option.value ~default (Sys.getenv_opt "LIQUIDSOAP_DUNE_TARGET"))

let excluded name =
  match Sys.getenv_opt "LIQUIDSOAP_MINIMAL_EXCLUDE_DEPS" with
    | None -> false
    | Some deps -> List.mem name (split deps)

let pkg_config configurator context =
  Option.iter
    (Unix.putenv "PKG_CONFIG_PATH")
    (Sys.getenv_opt ("PKG_CONFIG_PATH_" ^ context));
  let program =
    Option.value ~default:"pkg-config"
      (Sys.getenv_opt ("PKG_CONFIG_" ^ context))
  in
  fun args ->
    match C.Process.run configurator program args with
      | { exit_code = 0; stdout } -> Ok (split stdout)
      | { stderr; stdout } ->
          Error (String.concat " " (split (stderr ^ " " ^ stdout)))
      | exception _ -> Error (Printf.sprintf "%s could not be run" program)

let query configurator context name requirements =
  if excluded name then Error "excluded by LIQUIDSOAP_MINIMAL_EXCLUDE_DEPS"
  else (
    let pkg_config = pkg_config configurator context in
    let ( let* ) = Result.bind in
    let* _ = pkg_config ("--print-errors" :: "--exists" :: requirements) in
    let packages =
      List.map (fun requirement -> List.hd (split requirement)) requirements
    in
    let* cflags = pkg_config ("--cflags" :: packages) in
    let* libs = pkg_config ("--libs" :: packages) in
    Ok (cflags, libs))

let () =
  match Array.to_list Sys.argv with
    | _ :: default_context :: name :: requirements ->
        let configurator = C.create name in
        let available, reason, cflags, libs =
          match
            query configurator (context default_context) name requirements
          with
            | Ok (cflags, libs) -> ("true", "yes", cflags, libs)
            | Error reason -> ("false", "no: " ^ reason, [], [])
        in
        write (name ^ "_available") available;
        write (name ^ "_status") reason;
        C.Flags.write_sexp (name ^ "_c_flags.sexp") cflags;
        C.Flags.write_sexp (name ^ "_c_library_flags.sexp") libs
    | _ -> failwith "usage: detect.exe CONTEXT NAME REQUIREMENT..."
