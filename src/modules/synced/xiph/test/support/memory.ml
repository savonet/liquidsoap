(** Memory of the process, and not only of OCaml. *)

let resident () =
  let command = Printf.sprintf "ps -o rss= -p %d" (Unix.getpid ()) in
  1024 * int_of_string (String.trim (Reference.output command))

(** Without OCaml's heap. *)
let outside_ocaml () = resident () - (8 * (Gc.quick_stat ()).heap_words)

(* Sanitizers keep much more, and find leaks by themselves. *)
let limit_factor = if Sys.getenv_opt "ASAN_OPTIONS" = None then 1 else 10

(** [check_flat name ~limit f] runs [f] until the memory has settled, then many
    more times, and checks that it grows by less than [limit] bytes. *)
let check_flat ?(warm_up = 200) ?(count = 1000) ?(measure = resident) name
    ~limit f =
  for _ = 1 to warm_up do
    f ()
  done;
  Gc.full_major ();
  Gc.compact ();
  let before = measure () in
  for _ = 1 to count do
    f ()
  done;
  Gc.full_major ();
  Gc.compact ();
  let growth = measure () - before in
  Check.that
    (growth < limit * limit_factor)
    "%s: memory grew by %d kB" name (growth / 1024)
