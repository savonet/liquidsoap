(* A wait that blocks the calling thread inside the time source's own mechanism. *)
type blocking_wait = {
  (* Waits for a target time, and tells whether it came, the time source ended,
     or the wait was interrupted. *)
  until :
    interrupted:(unit -> bool) ->
    Duppy.Time.t ->
    [ `Due | `Ended | `Interrupted ];
  interrupt : unit -> unit;
}

(* How a clock rests on a time source: [`Timer] gives the delay left until a
   target time, [`Blocking] waits by itself. *)
type wait =
  [ `Timer of Duppy.Time.t -> Duppy.Time.t | `Blocking of blocking_wait ]

type time_source = { label : string; now : unit -> Duppy.Time.t; wait : wait }

(* A sync source the clock rests on: its own time source and latency limits,
   each defaulting to the clock's. *)
type timed = {
  time_source : time_source option;
  latency : Duppy.Time.t option;
  max_latency : Duppy.Time.t option;
}

(* [`Self_paced] takes real time to produce data, so the clock never rests;
   [`Timed] has the clock rest on a time source. *)
type pacing = [ `Self_paced | `Timed of timed ]
type t = { identity : int; name : string; pacing : pacing }

let identities = Atomic.make 0

let make ~name pacing =
  { identity = Atomic.fetch_and_add identities 1; name; pacing }

(* A timed sync source on the clock's defaults. *)
let generic ~name =
  make ~name (`Timed { time_source = None; latency = None; max_latency = None })

let equal a b = a.identity = b.identity

let same a b =
  match (a, b) with
    | None, None -> true
    | Some a, Some b -> equal a b
    | _ -> false

(* Whether following the sync source blocks the thread, in a device or in a
   blocking wait. *)
let blocks sync_source =
  match sync_source.pacing with
    | `Self_paced -> true
    | `Timed { time_source = Some { wait = `Blocking _ } } -> true
    | `Timed _ -> false

let string_of_pacing = function
  | `Self_paced -> "self-paced"
  | `Timed _ -> "timed"

(* The time source over the scheduler's time, always present. *)
let builtin =
  {
    label = "ocaml";
    now = Duppy.Time.now;
    wait = `Timer (fun target -> Duppy.Time.(target - now ()));
  }

let time_sources : (string, time_source) Hashtbl.t = Hashtbl.create 2
let () = Hashtbl.replace time_sources builtin.label builtin
let find_time_source name = Hashtbl.find_opt time_sources name
