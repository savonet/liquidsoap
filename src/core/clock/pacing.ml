(** Pacing: who sets the pace of a clock's stream, and what runs its loop
    (spec/pacing.md).

    The loop in [Life] calls this module at two points of every tick:

    - [pacing_point], at the start of a tick. It reads the sync source of each
      animated source. On a change it settles the clock's single sync source
      ([single_sync_source]), whether the clock blocks ([update_blocking]), what
      runs its loop ([change_animator]) and the time source it follows
      ([switch]).
    - [between_ticks], after a tick. A clock ahead of its time source rests
      ([rest_until]). A late clock warns or resets its stream ([reset]). A task
      that kept its worker for a time box releases it ([time_box]).

    [wanted_animator] chooses between a scheduler task and a thread. The
    [Context] and [Hop] effects reach the handler that [Life] installs around
    the loop: [Context] gives the clock of the running tick, [Hop] continues the
    tick on another animator. *)

open Settings
open Status
open Event
open State
open Activation

(* Makes the clock pace on [tracked], or on its default time source for [None],
   anchored at the current stream time. *)
let switch c st tracked =
  let pace = Atomic.get st.pace in
  let time_source =
    match tracked with
      | Some { Sync_source.pacing = `Timed { time_source = Some time_source } }
        ->
          time_source
      | _ -> st.default_time_source
  in
  Atomic.set st.pace
    {
      time_source;
      offset = Time.(time_source.now () - stream_time st);
      followed = tracked;
    };
  update_figures st (fun figures ->
      { figures with switches = figures.switches + 1 });
  let sync_name = Option.map (fun (s : Sync_source.t) -> s.name) in
  emit c
    (Sync_source_switch
       {
         from = sync_name pace.followed;
         into = sync_name tracked;
         pacing =
           Option.map
             (fun (s : Sync_source.t) -> Sync_source.string_of_pacing s.pacing)
             tracked;
         latency = latency st;
         max_latency = max_latency st;
       })

let reporting st =
  List.filter_map
    (fun (source, member) ->
      match member.sync with
        | Some answer when not (Atomic.get member.removed) ->
            Some (source, member, answer)
        | _ -> None)
    (members st)

let distinct_sync_sources reporting =
  List.fold_left
    (fun distinct (_, _, { pacer }) ->
      if List.exists (Sync_source.equal pacer) distinct then distinct
      else pacer :: distinct)
    [] reporting

(* The one sync source of the clock; with several, the source that changed last
   fails with a sync error and its answer is dropped. *)
let rec single_sync_source c st =
  let reporting = reporting st in
  match distinct_sync_sources reporting with
    | [] -> None
    | [sync] -> Some sync
    | _ ->
        let last (_, _, a) (_, _, b) = Int.compare b.rank a.rank in
        let source, member, _ = List.hd (List.sort last reporting) in
        let error =
          sync_error ~clock:(clock_name c)
            (List.map (fun (source, _, { pacer }) -> (source, pacer)) reporting)
        in
        member.sync <- None;
        source_error c st source (fun () -> raise error);
        single_sync_source c st

(* Logs that a clock that stopped blocking keeps its thread for the lease. *)
let announce_lease c st =
  match Atomic.get st.animator with
    | Some (`Thread, _)
      when Time.(lease_left st > zero)
           && conf_task#get && c.sync_mode <> `Unsynced ->
        emit c (Thread_lease { lease = lease_left st })
    | _ -> ()

(* The thread a clock moves to is leased when the blocking source came back
   within a lease of leaving. *)
let detect_flap c st ~at =
  match st.last_unblocked with
    | Some left
      when (not st.leased)
           && Time.(at - left <= of_seconds conf_thread_lease#get) ->
        st.leased <- true;
        emit c
          (Flap
             {
               gap = Time.(at - left);
               lease = Time.of_seconds conf_thread_lease#get;
             })
    | _ -> ()

(* The first animated source whose I/O may block. *)
let blocking_io st =
  List.find_map
    (fun ((source : source), member) ->
      if member.blocking_io && not (Atomic.get member.removed) then
        Some source#id
      else None)
    (members st)

(* Recomputes whether the clock blocks; a change updates the lease and tells the
   parent. *)
let update_blocking c st =
  let blocking =
    (match Atomic.get st.tracked with
      | Some sync -> Sync_source.blocks sync
      | None -> false)
    || blocking_io st <> None
    || Atomic.get st.sub_blocking > 0
  in
  if Atomic.exchange st.blocking blocking <> blocking then begin
    let at = Time.now () in
    if blocking then begin
      detect_flap c st ~at;
      st.unblocked_at <- None
    end
    else begin
      st.unblocked_at <- Some at;
      st.last_unblocked <- Some at;
      announce_lease c st
    end;
    tell_parent c blocking
  end

(* What should run the loop, and why. *)
let wanted_animator c st =
  if Atomic.get st.blocking then
    ( `Thread,
      match Atomic.get st.tracked with
        | Some sync when Sync_source.blocks sync -> "blocks: " ^ sync.name
        | _ -> (
            match blocking_io st with
              | Some id -> "blocks: " ^ id
              | None -> "blocks: sub-clock") )
  else if c.sync_mode = `Unsynced then (`Thread, "unsynced")
  else if not conf_task#get then (`Thread, "tasks off")
  else if Time.(lease_left st > zero) then (`Thread, "lease")
  else (`Task, "rests")

(* [Context] asks for the clock whose loop runs the calling code; [Hop]
   continues that loop on another animator. *)
type _ Effect.t +=
  | Context : (clock * streaming) option Effect.t
  | Hop : animator -> unit Effect.t

(* The clock whose loop runs the calling code, if any. *)
let context () = try Effect.perform Context with Effect.Unhandled _ -> None

(* Whether the calling code runs inside the loop of [c], which for a sub-clock
   is that of a clock above it. *)
let animating c =
  match context () with
    | None -> false
    | Some (current, _) ->
        let rec runs_on_loop c =
          c == current
          ||
            match Atomic.get c.parent with
            | Some parent -> runs_on_loop (get parent)
            | None -> false
        in
        runs_on_loop c

(* Moves the loop to the wanted animator when it differs from the current one. *)
let change_animator c st =
  match Atomic.get st.animator with
    | Some (current, _) ->
        let wanted, why = wanted_animator c st in
        if wanted <> current then begin
          Atomic.set st.animator (Some (wanted, why));
          update_figures st (fun figures ->
              { figures with animator_changes = figures.animator_changes + 1 });
          emit c (Animator_change { from = current; into = wanted; why });
          Effect.perform (Hop wanted);
          st.worker_since <- Time.now ()
        end
        else Atomic.set st.animator (Some (current, why))
    | None -> ()

(* Reads a source's sync source and records a change; the fold tells whether any
   source changed. *)
let read_sync st changed ((source : source), member) =
  let sync = source#sync_source in
  if Sync_source.same sync (Option.map (fun answer -> answer.pacer) member.sync)
  then changed
  else begin
    st.changes_applied <- st.changes_applied + 1;
    member.sync <-
      Option.map (fun pacer -> { pacer; rank = st.changes_applied }) sync;
    true
  end

(* Start of a tick: reads the sync sources and, on a change, settles the tracked
   one, the animator and the pace. *)
let pacing_point c st =
  let changed = List.fold_left (read_sync st) false (members st) in
  let lease_over = st.unblocked_at <> None && Time.(lease_left st <= zero) in
  if lease_over then begin
    st.unblocked_at <- None;
    st.leased <- false
  end;
  if Atomic.exchange st.dirty false || changed || lease_over then begin
    let tracked = single_sync_source c st in
    Atomic.set st.tracked tracked;
    update_blocking c st;
    change_animator c st;
    if
      c.sync_mode = `Automatic
      && not (Sync_source.same tracked (Atomic.get st.pace).followed)
    then switch c st tracked
  end

(* Gives the worker or the thread up for a rest or a release, and returns the
   time spent away. *)
let park c st ?delay what =
  let started = Time.now () in
  Atomic.set st.activity
    (match what with `Rest -> `Resting | `Release -> `Released);
  (match (Atomic.get st.animator, what) with
    | Some (`Task, _), `Release -> Duppy.reschedule ~priority:`Clock scheduler
    | Some (`Task, _), _ -> Parker.park_task ?delay st.parker
    | _ -> Parker.park_thread ?delay st.parker);
  let real_time = Time.now () in
  let spent = Time.(real_time - started) in
  st.worker_since <- real_time;
  Atomic.set st.activity `Idle;
  if Event.wants_debug ~log:(logger c) then emit c (Park { what; delay; spent });
  spent

(* Rests until the delay is spent or the clock stops, and splits the time
   between resting and waiting for a worker. *)
let rest_on_timer c st delay_until =
  let rec rest () =
    let delay = delay_until () in
    if Time.(delay > zero) && running c then begin
      let spent = park c st ~delay `Rest in
      update_figures st (fun figures ->
          {
            figures with
            resting = Time.(figures.resting + min spent delay);
            no_worker = Time.(figures.no_worker + max zero (spent - delay));
          });
      rest ()
    end
  in
  rest ();
  update_figures st (fun figures -> { figures with rests = figures.rests + 1 })

(* Rests in a time source's blocking wait, and stops the clock when the time
   source ends. *)
let rest_on_wait c st (wait : Sync_source.blocking_wait) target =
  let started = Time.now () in
  Atomic.set st.interrupt_wait wait.interrupt;
  Atomic.set st.activity `Resting;
  let result =
    Fun.protect
      ~finally:(fun () ->
        Atomic.set st.interrupt_wait ignore;
        Atomic.set st.activity `Idle)
      (fun () -> wait.until ~interrupted:(fun () -> not (running c)) target)
  in
  update_figures st (fun figures ->
      {
        figures with
        resting = Time.(figures.resting + (now () - started));
        rests = figures.rests + 1;
      });
  if result = `Ended then begin
    Option.iter
      (fun (sync : Sync_source.t) ->
        emit c (Sync_source_ended { sync_source = sync.name }))
      (Atomic.get st.pace).followed;
    ignore (request_stop c `Sync_source_ended)
  end

(* Rests until stream time [target] on the current time source.

   The deadline is the target on the time source, read again at every
   wake-up: delays are never added up. *)
let rest_until c st target =
  let { time_source; offset } = Atomic.get st.pace in
  match time_source.wait with
    | `Timer delay ->
        rest_on_timer c st (fun () -> delay Time.(target + offset))
    | `Blocking wait -> rest_on_wait c st wait Time.(target + offset)

(* Returns the figures since the last warning, and starts a new span. *)
let mark_warning st =
  let life = Atomic.get st.life in
  let since_last = span_figures st.warning life in
  restart_span st.warning ~mark:life ~since:(Time.now ());
  since_last

(* Moves the stream to the current time after too much lateness, and resets the
   animated sources. *)
let reset c st ~lateness =
  let ticks_before = Atomic.get st.ticks in
  let ticks_after = Time.to_count ~rate:st.main_rate (now st) / st.frame_size in
  Atomic.set st.ticks ticks_after;
  update_figures st (fun figures ->
      { figures with resets = figures.resets + 1 });
  emit c
    (Latency_reset
       { lateness; since_last = mark_warning st; ticks_before; ticks_after });
  let reset source =
    Option.iter (fun (a : active) -> a#reset) (active source)
  in
  List.iter (fun o -> reset o.source) (Atomic.get st.outputs);
  List.iter (fun ((source : source), _) -> reset source) (active_members st)

(* Rests when the stream leads by the latency, and warns or resets when it is
   late; returns whether the clock rested. *)
let rest_or_lateness c st =
  let current = now st in
  let target = stream_time st in
  if Time.(current < target) then
    Time.(target - current >= latency st)
    && begin
      rest_until c st target;
      true
    end
  else begin
    let lateness = Time.(current - target) in
    if Time.(lateness >= max_latency st) then reset c st ~lateness
    else if
      Time.(lateness >= of_seconds conf_log_delay_threshold#get)
      && elapsed ~at:(Time.now ()) st.warning.since
           (Time.of_seconds conf_log_delay#get)
    then emit c (Latency_warning { lateness; since_last = mark_warning st });
    false
  end

(* Releases the worker of a task that kept it for a time box. *)
let time_box c st =
  match Atomic.get st.animator with
    | Some (`Task, _)
      when Time.(now () - st.worker_since >= of_seconds conf_time_box#get) ->
        let spent = park c st `Release in
        update_figures st (fun figures ->
            {
              figures with
              released = Time.(figures.released + spent);
              releases = figures.releases + 1;
            })
    (* A clock thread shares its domain's runtime lock with a scheduler
       worker, which otherwise waits for the next tick of the master lock. *)
    | Some (`Thread, _) -> Thread.yield ()
    | _ -> ()

(* An unsynced clock with nothing ready waits a frame before ticking again:
   the sources that need a tick to become ready still get one. *)
let rest_while_idle c st =
  let until = Time.(now () + of_count ~rate:st.main_rate st.frame_size) in
  rest_on_timer c st (fun () -> Time.(until - now ()))

(* After a tick: rest, handle lateness, or give the worker a turn. *)
let between_ticks c st =
  stop_check ();
  if c.sync_mode = `Unsynced && not st.any_ready then rest_while_idle c st
  else if not (measures c st && rest_or_lateness c st) then time_box c st
