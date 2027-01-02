type mode = [ `Default | `Standalone | `Posix ]

let mode = `Standalone
let path = Filename.concat (Filename.dirname Sys.executable_name)
let rundir () = path "run"
let rundir_descr = "./run"
let logdir () = path "log"
let logdir_descr = "./log"
let liq_libs_dir () = path "libs"
let liq_libs_dir_descr = "./libs"

(* A relative directory would be looked for where liquidsoap is started. *)
let absolute_path name =
  let dir = Filename.dirname Sys.executable_name in
  let cwd = Sys.getcwd () in
  Sys.chdir dir;
  let dir = Sys.getcwd () in
  Sys.chdir cwd;
  Filename.concat dir name

let user_cache_override () = Some (absolute_path ".cache")
let user_cache_override_descr = "./.cache"
let system_cache_override () = Some (absolute_path "cache")
let system_cache_override_descr = "./cache"
