exception Invalid_configuration of string
exception Invalid_comment of string
exception Busy
exception Closed
exception Failed
exception Library_error of string

let () =
  Printexc.register_printer (function
    | Invalid_configuration reason -> Some ("Invalid configuration: " ^ reason)
    | Invalid_comment key -> Some (Printf.sprintf "Invalid comment: %S" key)
    | Busy -> Some "Object already in use by another call"
    | Closed -> Some "Object used after it was closed"
    | Failed -> Some "Object used after an error"
    | Library_error reason -> Some ("Codec library error: " ^ reason)
    | _ -> None)

type state = [ `Usable | `Seeking | `Finished | `Failed | `Closed ]
type guard = { mutable state : state; busy : bool Atomic.t }

let guard () = { state = `Usable; busy = Atomic.make false }

let exclusively guard f =
  if not (Atomic.compare_and_set guard.busy false true) then raise Busy;
  Fun.protect ~finally:(fun () -> Atomic.set guard.busy false) f

let run guard f =
  exclusively guard (fun () ->
      match guard.state with
        | `Closed -> raise Closed
        | `Failed | `Seeking -> raise Failed
        | `Usable | `Finished -> f ())

let close guard release =
  exclusively guard (fun () ->
      if guard.state <> `Closed then (
        guard.state <- `Closed;
        release ()))

let library f =
  try f () with Stdlib.Failure reason -> raise (Library_error reason)

let codec guard f =
  try library f
  with exn ->
    let backtrace = Printexc.get_raw_backtrace () in
    guard.state <- `Failed;
    Printexc.raise_with_backtrace exn backtrace

let encode guard f =
  run guard (fun () ->
      if guard.state = `Finished then invalid_arg "already finished";
      f ())

let finish guard ~nothing f =
  run guard (fun () ->
      if guard.state = `Finished then nothing
      else (
        let output = codec guard f in
        guard.state <- `Finished;
        output))

let seek guard source time f =
  exclusively guard (fun () ->
      (match guard.state with
        | `Closed -> raise Closed
        | `Failed -> raise Failed
        | `Usable | `Finished | `Seeking -> ());
      if Float.is_nan time then invalid_arg "seek to nan";
      if not (Input.can_seek source) then raise Input.Not_seekable;
      guard.state <- `Seeking;
      let position = f () in
      if guard.state = `Seeking then guard.state <- `Usable;
      position)

let check_samples ~channels data offset length =
  if Array.length data <> channels then
    invalid_arg
      (Printf.sprintf "%d channels given, %d expected" (Array.length data)
         channels);
  let samples = Array.length data.(0) in
  if Array.exists (fun channel -> Array.length channel <> samples) data then
    invalid_arg "channels of different lengths";
  if offset < 0 || length < 0 || offset > samples - length then
    invalid_arg "offset or length out of range"

let check_range name value minimum maximum =
  if value < minimum || maximum < value then
    raise
      (Invalid_configuration
         (Printf.sprintf "%s is %d, out of %d to %d" name value minimum maximum))
