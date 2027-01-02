(** Every check is counted, and {!finish} fails when there was none. *)

let count = ref 0
let finished = ref false

(* A program that stops before {!finish} has not checked everything. *)
let () =
  at_exit (fun () ->
      if not !finished then (
        prerr_endline "the test did not finish";
        Unix._exit 1))

let fail fmt =
  Printf.ksprintf
    (fun message ->
      Printf.eprintf "FAILED %s: %s\n%!"
        (Filename.basename Sys.argv.(0))
        message;
      exit 1)
    fmt

let that condition fmt =
  Printf.ksprintf
    (fun message -> if condition then incr count else fail "%s" message)
    fmt

let equal_int ~expected got fmt =
  Printf.ksprintf
    (fun message ->
      that (expected = got) "%s: expected %d, got %d" message expected got)
    fmt

let raises expected f fmt =
  Printf.ksprintf
    (fun message ->
      match f () with
        | _ -> fail "%s: nothing raised" message
        | exception exn ->
            that (expected exn) "%s: raised %s" message (Printexc.to_string exn))
    fmt

let invalid_argument = function Invalid_argument _ -> true | _ -> false

let invalid_configuration = function
  | Ogg.Invalid_configuration _ | Flac.Invalid_configuration _ -> true
  | _ -> false

let invalid_comment = function
  | Ogg.Invalid_comment _ | Flac.Invalid_comment _ -> true
  | _ -> false

let busy = function Ogg.Busy | Flac.Busy -> true | _ -> false
let closed = function Ogg.Closed | Flac.Closed -> true | _ -> false
let failed = function Ogg.Failed | Flac.Failed -> true | _ -> false

let not_seekable = function
  | Ogg.Not_seekable | Flac.Not_seekable -> true
  | _ -> false

let refused = function
  | Ogg.Reader.Not_ogg | Ogg.Reader.Unsupported _ | Flac.Decoder.Not_flac ->
      true
  | _ -> false

let finish () =
  (* Leak checkers do not see what OCaml's heap leads to. *)
  for _ = 1 to 3 do
    Gc.full_major ()
  done;
  if !count = 0 then fail "nothing was checked";
  finished := true;
  Printf.printf "%s: %d checks\n"
    (String.concat " "
       (Filename.remove_extension (Filename.basename Sys.argv.(0))
       :: List.tl (Array.to_list Sys.argv)))
    !count
