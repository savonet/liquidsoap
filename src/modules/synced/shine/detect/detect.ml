let write_sexp file lines =
  let oc = open_out file in
  output_string oc "(";
  output_string oc (String.concat " " lines);
  output_string oc ")";
  close_out oc

let write_bool file value =
  let oc = open_out file in
  output_string oc (if value then "true" else "false");
  close_out oc

external is_big_endian : unit -> bool = "ocaml_shine_is_big_endian"

let write_config_h ~has_shine_h =
  let oc = open_out "shine_config" in
  if is_big_endian () then output_string oc "#define IS_BIGENDIAN 1\n";
  if has_shine_h then output_string oc "#define HAVE_SHINE_SHINE_H 1\n";
  close_out oc

(* shine 4.0 moved its API to shine.h; 3.x only has layer3.h. *)
let shine_h_test =
  {|
#include <shine/shine.h>
int main(void) { return shine_encoder_delay(0) && SHINE_QUALITY_MAX; }
|}

let is_excluded name =
  match Sys.getenv_opt "LIQUIDSOAP_MINIMAL_EXCLUDE_DEPS" with
    | None -> false
    | Some excluded -> List.mem name (String.split_on_char ' ' excluded)

let set_pkg_config_for_context context_name =
  let sanitized =
    String.map (fun c -> if c = '.' then '_' else c) context_name
  in
  (match Sys.getenv_opt ("PKG_CONFIG_PATH_" ^ sanitized) with
    | Some path -> Unix.putenv "PKG_CONFIG_PATH" path
    | None -> ());
  match Sys.getenv_opt ("PKG_CONFIG_" ^ sanitized) with
    | Some path -> Unix.putenv "PKG_CONFIG" path
    | None -> ()

let () =
  let argv = Array.to_list Sys.argv |> List.tl in
  (match Sys.getenv_opt "LIQUIDSOAP_DUNE_TARGET" with
    | Some ctx -> set_pkg_config_for_context ctx
    | None -> (
        match argv with
          | "--context" :: context_name :: _ ->
              set_pkg_config_for_context context_name
          | _ -> ()));
  let open Configurator.V1 in
  let c = create "shine-detect" in
  let available, cflags, libs =
    if is_excluded "shine" then (false, [], [])
    else (
      match Pkg_config.get c with
        | None -> (false, [], [])
        | Some pc -> (
            match Pkg_config.query pc ~package:"shine" with
              | None -> (false, [], [])
              | Some conf -> (true, conf.cflags, conf.libs)))
  in
  let has_shine_h =
    available && c_test c ~c_flags:cflags ~link_flags:libs shine_h_test
  in
  write_config_h ~has_shine_h;
  write_bool "shine_available" available;
  write_sexp "shine_c_flags.sexp" cflags;
  write_sexp "shine_c_library_flags.sexp" libs
