open Settings
open Status
include Types.Event

let seconds = Time.to_seconds

let string_of_activity = function
  | `Idle -> "idle"
  | `Ticking since ->
      Printf.sprintf "in a tick for %.02fs" (seconds Time.(now () - since))
  | `Resting -> "resting"
  | `Released -> "released"

let string_of_breakdown (figures : figures) =
  Printf.sprintf
    "%d ticks, producing %.03fs, resting %.03fs, released %.03fs, no worker \
     %.03fs, slowest source: %s"
    figures.ticks
    (seconds figures.producing)
    (seconds figures.resting) (seconds figures.released)
    (seconds figures.no_worker)
    (or_none figures.slowest_source)

(* An unrecoverable error is the user's to act on: its message says it all. *)
let with_backtrace error backtrace text =
  match error with
    | Types.State.Unrecoverable _ -> text
    | _ -> text ^ "\n" ^ Printexc.raw_backtrace_to_string backtrace

let level_and_text = function
  | Start { top_level; controller; sync_mode; sources; animator } ->
      ( 3,
        Printf.sprintf "Starting %s clock%s, sync: %s, sources: %s%s"
          (if top_level then "top-level" else "nested")
          (match controller with
            | Some controller -> ", controlled by " ^ controller
            | None -> "")
          (string_of_sync_mode sync_mode)
          (String.concat ", "
             (List.map
                (fun (id, source_type) ->
                  Printf.sprintf "%s (%s)" id
                    (string_of_source_type source_type))
                sources))
          (match animator with
            | Some (animator, why) ->
                Printf.sprintf ", animated by a %s (%s)"
                  (string_of_animator animator)
                  why
            | None -> "") )
  | Animator_change { from; into; why } ->
      ( 3,
        Printf.sprintf "Animator changes from %s to %s (%s)"
          (string_of_animator from) (string_of_animator into) why )
  | Flap { gap; lease } ->
      ( 3,
        Printf.sprintf
          "The clock's blocking source came back %.01fs after it left: the \
           clock keeps this thread for %.01fs after each drop \
           (settings.clock.thread_lease)"
          (seconds gap) (seconds lease) )
  | Thread_lease { lease } ->
      ( 3,
        Printf.sprintf
          "The clock keeps its thread for %.01fs before it returns to a \
           scheduler task"
          (seconds lease) )
  | Sync_source_switch { from; into; pacing; latency; max_latency } -> (
      let limits =
        Printf.sprintf "latency: %.02fs, maximum latency: %.02fs"
          (seconds latency) (seconds max_latency)
      in
      ( 3,
        match (from, into, pacing) with
          | _, Some into, Some "self-paced" ->
              Printf.sprintf "Now paced by sync source %s" into
          | _, Some into, _ ->
              Printf.sprintf "Now following sync source %s (%s)" into limits
          | Some from, None, _ ->
              Printf.sprintf
                "Sync source %s left: the clock paces the stream (%s)" from
                limits
          | None, None, _ ->
              Printf.sprintf "The clock paces the stream (%s)" limits ))
  | Stop { reason; ticks; stream_time } ->
      ( 3,
        Printf.sprintf "Stopped: %s, after %d ticks (%.02fs)"
          (string_of_stop_reason reason)
          ticks (seconds stream_time) )
  | Failure { error; backtrace; source } ->
      ( 1,
        with_backtrace error backtrace
          (Printf.sprintf "Clock failed%s: %s"
             (match source with
               | Some source -> " in source " ^ source
               | None -> "")
             (Printexc.to_string error)) )
  | Source_failure { source; error; backtrace; handled } ->
      ( 2,
        with_backtrace error backtrace
          (Printf.sprintf "Source %s failed (%s): %s" source
             (if handled then "handled" else "no handler")
             (Printexc.to_string error)) )
  | Latency_warning { lateness; _ } ->
      ( 2,
        Printf.sprintf "Latency is too high: we must catchup %.2f seconds!"
          (seconds lateness) )
  | Latency_reset _ -> (2, "Too much latency! Resetting active sources...")
  | Long_tick { duration; slowest_source } ->
      ( 3,
        Printf.sprintf "A tick took %.03fs, slowest source: %s"
          (seconds duration) (or_none slowest_source) )
  | Park { what; delay; spent } ->
      ( 5,
        Printf.sprintf "%s%s: %.03fs"
          (match what with `Rest -> "Rest" | `Release -> "Release")
          (match delay with
            | Some delay -> Printf.sprintf " for %.03fs" (seconds delay)
            | None -> "")
          (seconds spent) )
  | Leak_warning { sources; status } ->
      ( 2,
        Printf.sprintf "This clock has %d sources: sources may be leaking.\n%s"
          sources (Status.report [status]) )
  | Id_kept { kept; dropped } ->
      (4, Printf.sprintf "Keeping id %s over %s after unification" kept dropped)
  | Sync_source_ended { sync_source } ->
      (3, Printf.sprintf "Sync source %s ended" sync_source)
  | Still_running { activity; slowest_source } ->
      ( 1,
        Printf.sprintf "Still running at shutdown: %s, slowest source: %s"
          (string_of_activity activity)
          (or_none slowest_source) )
  | Unknown_time_source { wanted; used } ->
      (2, Printf.sprintf "Unknown time source %s, using %s" wanted used)

let subscribers : (event -> unit) list Atomic.t = Atomic.make []
let on_event fn = push subscribers fn

(* The second line, at level 3, of the events that carry figures. *)
let details = function
  | Latency_warning { since_last; _ } ->
      Some ("Since the last warning: " ^ string_of_breakdown since_last)
  | Latency_reset { since_last; ticks_before; ticks_after; _ } ->
      Some
        (Printf.sprintf
           "Resetting from tick %d to tick %d. Since the last warning: %s"
           ticks_before ticks_after
           (string_of_breakdown since_last))
  | _ -> None

let emit ~(log : Log.t) ~clock kind =
  let level, text = level_and_text kind in
  log#f level "%s" text;
  Option.iter (log#important "%s") (details kind);
  List.iter (fun fn -> fn { clock; kind }) (Atomic.get subscribers)

(* Whether a level 5 event would reach a log or a subscriber. *)
let wants_debug ~(log : Log.t) = log#active 5 || Atomic.get subscribers <> []
