open Settings
open Status
open Event
open State

let rec add_pending c source =
  let pending = Atomic.get c.pending in
  if
    (not (List.memq source pending))
    && not (Atomic.compare_and_set c.pending pending (pending @ [source]))
  then add_pending c source
  else if is_top_level c then Registry.candidate c

(* Outputs attached and not activated yet. Until its clock starts, nothing else
   may refer to an output, which must still start then: an output built in a
   script function is unreachable as soon as the function returns. *)
let unactivated_outputs : source Queues.Queue.t = Queues.Queue.create ()

(* ponytail: linear in the outputs awaiting activation, which are few. *)
let release source =
  if role source = `Output then
    Queues.Queue.filter_out unactivated_outputs (fun other -> other == source)

(* A merge may move the handle to another clock while the source is added:
   the source then follows it. *)
let rec attach_pending t source =
  let c = get t in
  add_pending c source;
  if get t != c then attach_pending t source

let attach t source =
  if role source = `Output then Queues.Queue.push unactivated_outputs source;
  attach_pending t source

(* Sources attached again after a detach, by object id: their next activation
   is not counted towards the leak warning. *)
let reattached : (int, unit) Hashtbl.t = Hashtbl.create 16
let reattached_m = Mutex.create ()

let reattach t source =
  Mutex.protect reattached_m (fun () ->
      Hashtbl.replace reattached (Oo.id source) ());
  attach t source

let counted_activation source =
  Mutex.protect reattached_m (fun () ->
      let id = Oo.id source in
      let reattached_source = Hashtbl.mem reattached id in
      Hashtbl.remove reattached id;
      not reattached_source)

let rec forget_pending c source =
  let pending = Atomic.get c.pending in
  if
    List.memq source pending
    && not
         (Atomic.compare_and_set c.pending pending
            (List.filter (fun s -> s != source) pending))
  then forget_pending c source

(* Marks an animated source as removed and queues it for the next application of
   removals. *)
let queue_removal st source =
  Mutex.protect st.m (fun () ->
      Option.iter
        (fun member -> Atomic.set member.removed true)
        (Sources.find_opt st.animated source);
      push st.removals source)

(* Detaches a source: out of the pending sources at once, out of the run when
   removals are applied. *)
let detach t source =
  let c = get t in
  forget_pending c source;
  release source;
  Option.iter (fun st -> queue_removal st source) (streaming c)

(* Takes a source out of the run and puts its output to sleep.

   The lists change before the source sleeps: sleeping detaches its children,
   which queues further removals. *)
let remove_source c st source =
  let sleeps =
    Mutex.protect st.m (fun () ->
        let mine, others =
          List.partition (fun o -> o.source == source) (Atomic.get st.outputs)
        in
        Atomic.set st.outputs others;
        let member = Sources.find_opt st.animated source in
        Sources.remove st.animated source;
        let others queue =
          Queues.WeakQueue.filter_out queue (fun other -> other == source)
        in
        others st.animated_sources;
        others st.passive;
        if member <> None then Atomic.set st.dirty true;
        List.map (fun o -> o.sleep) mine)
  in
  List.iter (quietly c "putting a source to sleep") sleeps

(* Applies the queued removals, including those that sleeping sources queue. *)
let rec apply_removals c st =
  match Atomic.exchange st.removals [] with
    | [] -> ()
    | sources ->
        List.iter (remove_source c st) (List.rev sources);
        apply_removals c st

(* Runs [fn] for a source; an error detaches the source, then goes to the
   handlers or fails the clock. *)
let source_error c st (source : source) fn =
  stop_check ();
  try fn () with
    | Stop_signal -> raise Stop_signal
    | error ->
        let backtrace = Printexc.get_raw_backtrace () in
        let handlers = Atomic.get c.error_handlers in
        emit c
          (Source_failure
             { source = source#id; error; backtrace; handled = handlers <> [] });
        forget_pending c source;
        queue_removal st source;
        if handlers = [] then begin
          st.failing <- Some source#id;
          Printexc.raise_with_backtrace error backtrace
        end;
        List.iter (fun handler -> handler error backtrace) handlers

let track st (source : source) role =
  let member =
    {
      role;
      removed = Atomic.make false;
      sync = None;
      blocking_io = source#blocking_io;
    }
  in
  Mutex.protect st.m (fun () ->
      Sources.replace st.animated source member;
      Queues.WeakQueue.push st.animated_sources source;
      if List.memq source (Atomic.get st.removals) then
        Atomic.set member.removed true);
  if member.blocking_io then Atomic.set st.dirty true;
  member

(* Brings a pending source into the run: an output is woken up, an active source
   is tracked, a passive one is listed. *)
let activate_source st (source : source) =
  match role source with
    | `Passive ->
        Mutex.protect st.m (fun () ->
            if not (Queues.WeakQueue.exists st.passive (( == ) source)) then
              Queues.WeakQueue.push st.passive source)
    | `Active -> ignore (track st source `Active)
    | `Output ->
        let activation = source#wake_up source in
        let sleep () = source#sleep activation in
        let member =
          try track st source `Output
          with error ->
            let backtrace = Printexc.get_raw_backtrace () in
            (try sleep () with _ -> ());
            Printexc.raise_with_backtrace error backtrace
        in
        Mutex.protect st.m (fun () ->
            Atomic.set st.outputs
              (Atomic.get st.outputs @ [{ sleep; source; member }]))

let rec pop_pending c =
  match Atomic.get c.pending with
    | [] -> None
    | source :: rest as pending ->
        if Atomic.compare_and_set c.pending pending rest then (
          release source;
          Some source)
        else pop_pending c

let crossed_multiple ~before ~after threshold =
  threshold > 0 && before / threshold <> after / threshold

(* Activates every pending source, and logs a leak warning at each threshold. *)
let activate c st =
  let rec batch count =
    match pop_pending c with
      | None -> count
      | Some source ->
          source_error c st source (fun () -> activate_source st source);
          batch (if counted_activation source then count + 1 else count)
  in
  let count = batch 0 in
  if count > 0 then begin
    let before = Atomic.fetch_and_add c.activated count in
    let after = before + count in
    if crossed_multiple ~before ~after conf_leak_warning#get then
      emit c
        (Leak_warning { activated = after; status = Inspect.clock_status c })
  end
