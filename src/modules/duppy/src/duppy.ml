(*****************************************************************************

  Duppy, a task scheduler for OCaml.
  Copyright 2003-2010 Savonet team

  This program is free software; you can redistribute it and/or modify
  it under the terms of the GNU General Public License as published by
  the Free Software Foundation; either version 2 of the License, or
  (at your option) any later version.

  This program is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
  GNU General Public License for more details, fully stated in the COPYING
  file at the root of the liquidsoap distribution.

  You should have received a copy of the GNU General Public License
  along with this program; if not, write to the Free Software
  Foundation, Inc., 59 Temple Place, Suite 330, Boston, MA  02111-1307  USA

 *****************************************************************************)

module Pcre = Re.Pcre

module Time = struct
  type t = int

  let nanoseconds_per_second = 1_000_000_000
  let now () = Int64.to_int Runtime_events.Timestamp.(to_int64 (get_current ()))
  let zero = 0

  (* [Float.to_int] is unspecified out of range: an infinite timeout must stay
     "never", not wrap into the past. *)
  let of_seconds s =
    let ns = Float.round (s *. 1e9) in
    if Float.is_nan ns || ns >= Float.of_int max_int then max_int
    else if ns <= Float.of_int min_int then min_int
    else Float.to_int ns

  let to_seconds t = Float.of_int t *. 1e-9

  (* Split at the second so that [count * 1e9] never overflows. *)
  let of_count ~rate count =
    (count / rate * nanoseconds_per_second)
    + (((count mod rate * nanoseconds_per_second) + rate - 1) / rate)

  let to_count ~rate t =
    (t / nanoseconds_per_second * rate)
    + (t mod nanoseconds_per_second * rate / nanoseconds_per_second)

  let ( + ) a b =
    let sum = a + b in
    if a >= 0 && b >= 0 && sum < 0 then max_int
    else if a < 0 && b < 0 && sum >= 0 then min_int
    else sum

  let ( - ) a b =
    let difference = a - b in
    if a >= 0 && b < 0 && difference < 0 then max_int
    else if a < 0 && b >= 0 && difference >= 0 then min_int
    else difference

  let compare = Int.compare
  let equal = Int.equal
  let ( < ) (x : t) y = x < y
  let ( <= ) (x : t) y = x <= y
  let ( > ) (x : t) y = x > y
  let ( >= ) (x : t) y = x >= y
  let min = Int.min
  let max = Int.max
end

type fd = Unix.file_descr
type event = [ `Delay of float | `Write of fd | `Read of fd ]

(** A submitted task: what it waits on and what to run with whichever of its
    events occurred. [fds] are the distinct descriptors of [events], in the
    order the core reports on them. [pinned] is the one worker allowed to run
    it, by domain. A task given a [ticket] can be withdrawn, and [claimed] is
    then set by whichever of its handler and its withdrawal comes first; [0] and
    an unused flag otherwise. *)
type 'a t = {
  prio : 'a;
  t0 : Time.t;
  events : event list;
  fds : fd array;
  fire : event list -> 'a t list;
  pinned : int option;
  ticket : int;
  claimed : bool Atomic.t;
}

(** The scheduler's core, specified in SPEC.md. Tasks are known to it by a
    handle and plain data: no OCaml value crosses this interface. *)
module Core = struct
  type t

  external create : fd -> fd -> bool -> t = "duppy_stub_create"
  external backend : t -> string = "duppy_stub_backend"
  external start : t -> int -> int -> unit = "duppy_stub_start"

  external start_growing : t -> int -> int -> int -> unit
    = "duppy_stub_start_growing"

  external await_growth : t -> float -> int = "duppy_stub_await_growth"
  external sleep : t -> float -> bool = "duppy_stub_sleep"
  external stop : t -> unit = "duppy_stub_stop"
  external reserve : t -> int -> int = "duppy_stub_reserve" [@@noalloc]
  external slots : t -> int = "duppy_stub_slots" [@@noalloc]
  external error : t -> string = "duppy_stub_error"

  external submit :
    t ->
    int ->
    int ->
    int ->
    int ->
    int ->
    float ->
    fd array ->
    int array ->
    int ->
    unit = "duppy_stub_submit_bytecode" "duppy_stub_submit"

  (** The handle of the waiting task with this ticket, now withdrawn, or -1. *)
  external withdraw : t -> int -> int = "duppy_stub_withdraw"
  [@@noalloc]

  external take : t -> int -> int array -> int = "duppy_stub_take" [@@noalloc]
  external wait : t -> int -> unit = "duppy_stub_wait"

  external blocking_done : t -> int -> unit = "duppy_stub_blocking_done"
  [@@noalloc]

  (** What [take] hands over, in the order of [duppy_work]. *)
  let work = function
    | 0 -> `None
    | 1 -> `Batch
    | 2 -> `One_direct
    | 3 -> `One_threaded
    | 4 -> `Stopped
    | 5 -> `Failed
    | _ -> assert false

  let ranks = 64
  let read = 1
  let write = 2
  let any_worker = -1
  let every_worker = -1
end

(** Handles to values, issued and resolved without a lock. A handle is passed
    from the domain that adds a value to the one that takes it through the core,
    whose own lock orders the two accesses. *)
module Slab = struct
  let chunk_bits = 12
  let chunk_size = 1 lsl chunk_bits
  let chunk_count = 1 lsl 12

  type 'a t = {
    chunks : 'a option array Atomic.t array;
    next : int Atomic.t;
    free : int list Atomic.t;
  }

  let create () =
    {
      chunks = Array.init chunk_count (fun _ -> Atomic.make [||]);
      next = Atomic.make 0;
      free = Atomic.make [];
    }

  let rec reuse t =
    match Atomic.get t.free with
      | [] -> Atomic.fetch_and_add t.next 1
      | handle :: rest as free ->
          if Atomic.compare_and_set t.free free rest then handle else reuse t

  let rec release t handle =
    let free = Atomic.get t.free in
    if not (Atomic.compare_and_set t.free free (handle :: free)) then
      release t handle

  let chunk t handle =
    if handle lsr chunk_bits >= chunk_count then
      failwith "Duppy: too many tasks";
    let cell = t.chunks.(handle lsr chunk_bits) in
    match Atomic.get cell with
      | [||] as empty ->
          let fresh = Array.make chunk_size None in
          if Atomic.compare_and_set cell empty fresh then fresh
          else Atomic.get cell
      | chunk -> chunk

  let add t v =
    let handle = reuse t in
    (chunk t handle).(handle land (chunk_size - 1)) <- Some v;
    handle

  let take t handle =
    let chunk = chunk t handle in
    let slot = handle land (chunk_size - 1) in
    let v = chunk.(slot) in
    chunk.(slot) <- None;
    release t handle;
    v

  let clear t = Array.iter (fun cell -> Atomic.set cell [||]) t.chunks
end

let fds_of_events events =
  List.sort_uniq compare
    (List.filter_map
       (function `Read fd | `Write fd -> Some fd | `Delay _ -> None)
       events)

let interest_for fd events =
  List.fold_left
    (fun acc ev ->
      match ev with
        | `Read f when f = fd -> acc lor Core.read
        | `Write f when f = fd -> acc lor Core.write
        | _ -> acc)
    0 events

let earliest_delay events =
  List.fold_left
    (fun earliest -> function
      | `Delay d -> Float.min earliest d | _ -> earliest)
    infinity events

(** Which of [t]'s events occurred, from what the core wrote at [position]: its
    handle, whether its delay elapsed, then a mask for each of [t.fds]. *)
let fired_events t taken position =
  let elapsed = Time.(to_seconds (now () - t.t0)) in
  let expired = taken.(position + 1) = 1 in
  let earliest = earliest_delay t.events in
  let occurred fd flag =
    let rec find i =
      i < Array.length t.fds
      &&
      if t.fds.(i) = fd then taken.(position + 2 + i) land flag <> 0
      else find (i + 1)
    in
    find 0
  in
  List.filter
    (function
      | `Delay d -> expired && (d <= earliest || elapsed >= d)
      | `Read fd -> occurred fd Core.read
      | `Write fd -> occurred fd Core.write)
    t.events

type execution_class = [ `Immediate | `Direct | `Threaded ]

(** Wraps every task body. Effect handlers do not cross the thread a task is
    dispatched to, so a caller whose tasks need one installs it here. *)
type wrapper = { wrap : 'a. (unit -> 'a) -> 'a }

(** One domain or thread of the pool. [taken] receives what the core hands this
    worker. [blocking] counts the tasks parked on its auxiliary threads, which
    live in [aux_pending] and the fields around it. *)
type 'a worker = {
  index : int;
  accepts : 'a -> bool;
  (* Set by [start] from the spawned domain; stays [-1] on a thread pool. *)
  mutable domain : int;
  taken : int array;
  blocking : int Atomic.t;
  (* Threads started by [thread] that live on this worker's domain. *)
  threads : int Atomic.t;
  aux_m : Mutex.t;
  aux_c : Condition.t;
  mutable aux_pending : (unit -> unit) list;
  mutable aux_busy : int;
  mutable aux_total : int;
  (* The fewest idle auxiliary threads since the last sweep: that many went
     unused for the whole interval. *)
  mutable aux_idle_low : int;
  (* How many idle auxiliary threads the last sweep asked to exit. *)
  mutable aux_retire : int;
}

type member = [ `Domain of unit Domain.t | `Thread of Thread.t ]

type 'a scheduler = {
  on_error : exn -> Printexc.raw_backtrace -> unit;
  on_fatal : exn -> Printexc.raw_backtrace -> unit;
  mutable log : (string -> unit) option;
  rank : 'a -> int;
  classify : 'a -> execution_class;
  wrapper : wrapper;
  core : Core.t;
  wake_read : fd;
  wake_write : fd;
  tasks : 'a t Slab.t;
  (* Submitted before the pool exists, which is what decides who may take
     them. *)
  pending : 'a t list Atomic.t;
  started : bool Atomic.t;
  running : bool Atomic.t;
  stopped : bool Atomic.t;
  mutable threaded : bool;
  mutable selective : bool;
  (* The running workers: a growing pool appends to it. *)
  mutable workers : 'a worker list;
  mutable members : member list;
  (* Held while the pool grows, so that [stop] joins every member. *)
  grow_m : Mutex.t;
}

let default_on_fatal exn bt =
  Printf.eprintf "Duppy: event loop crashed with %s\n%s\n%!"
    (Printexc.to_string exn)
    (Printexc.raw_backtrace_to_string bt);
  exit 1

(* Set once the program exits: its exit handlers then tear down what the loops
   wait on (Windows' Unix stops Winsock), so a loop failing after that ends with
   the program instead of crashing it. *)
let exiting = Atomic.make false
let () = at_exit (fun () -> Atomic.set exiting true)
let fatal s exn bt = if not (Atomic.get exiting) then s.on_fatal exn bt

(* Forces the portable backend, so that it runs where a native one exists. *)
let forced_fallback () = Sys.getenv_opt "DUPPY_BACKEND" = Some "poll"

let create ?(on_error = Printexc.raise_with_backtrace)
    ?(on_fatal = default_on_fatal) ?(rank = fun _ -> 0)
    ?(classify : 'a -> execution_class = fun _ -> `Threaded)
    ?(wrapper = { wrap = (fun fn -> fn ()) }) () =
  (* A socket pair rather than a pipe: on Windows only sockets can be made
     non-blocking, and a blocking wake-up write could hang its caller. *)
  let wake_read, wake_write = Unix_utils.socketpair () in
  Unix.set_nonblock wake_write;
  {
    on_error;
    on_fatal;
    log = None;
    rank;
    classify;
    wrapper;
    core = Core.create wake_read wake_write (forced_fallback ());
    wake_read;
    wake_write;
    tasks = Slab.create ();
    pending = Atomic.make [];
    started = Atomic.make false;
    running = Atomic.make false;
    stopped = Atomic.make false;
    threaded = false;
    selective = false;
    workers = [];
    members = [];
    grow_m = Mutex.create ();
  }

let started s = Atomic.get s.started
let log s fn = match s.log with None -> () | Some log -> log (fn ())
let worker_for s domain = List.find_opt (fun w -> w.domain = domain) s.workers

exception Unknown_domain of int

let class_code = function `Immediate -> 0 | `Direct -> 1 | `Threaded -> 2

(** Workers that declare what they accept are told to the core as one bit each.
*)
let accepted_by s prio =
  if not s.selective then Core.every_worker
  else
    List.fold_left
      (fun mask w -> if w.accepts prio then mask lor (1 lsl w.index) else mask)
      0 s.workers

let remove_from_core s ticket =
  let handle = Core.withdraw s.core ticket in
  if handle >= 0 then ignore (Slab.take s.tasks handle)

let submit s t =
  if not (Atomic.get s.stopped) then begin
    let rank = s.rank t.prio in
    if rank < 0 || rank >= Core.ranks then
      invalid_arg "Duppy: rank out of range";
    let pin =
      match t.pinned with
        | None -> Core.any_worker
        | Some domain -> (
            match worker_for s domain with
              | Some w -> w.index
              | None -> raise (Unknown_domain domain))
    in
    let delay =
      match earliest_delay t.events with
        | d when d = infinity -> -1.
        | d -> Float.max 0. (d -. Time.(to_seconds (now () - t.t0)))
    in
    let handle = Slab.add s.tasks t in
    (try
       Core.submit s.core handle rank
         (class_code (s.classify t.prio))
         pin (accepted_by s t.prio) delay t.fds
         (Array.map (fun fd -> interest_for fd t.events) t.fds)
         t.ticket
     with exn ->
       ignore (Slab.take s.tasks handle);
       raise exn);
    (* A withdrawal that ran while the task was held found nothing to remove. *)
    if t.ticket <> 0 && Atomic.get t.claimed then remove_from_core s t.ticket
  end

let flush_pending s =
  List.iter (submit s) (List.rev (Atomic.exchange s.pending []))

let rec hold s t =
  let pending = Atomic.get s.pending in
  if not (Atomic.compare_and_set s.pending pending (t :: pending)) then hold s t

(* A task held just as the pool starts is flushed by whoever looks last. *)
let add_t s tasks =
  List.iter
    (fun t ->
      if Atomic.get s.running then submit s t
      else begin
        hold s t;
        if Atomic.get s.running then flush_pending s
      end)
    tasks

module Task = struct
  (** Events and tasks from the user's point-of-view. *)

  type nonrec event = event

  type ('a, 'b) task = {
    priority : 'a;
    events : 'b list;
    handler : 'b list -> ('a, 'b) task list;
  }

  let unclaimed = Atomic.make false

  let rec t_of_task ?domain ?(ticket = 0) (task : ('a, [< event ]) task) =
    let events = (task.events :> event list) in
    let claimed = if ticket = 0 then unclaimed else Atomic.make false in
    {
      prio = task.priority;
      t0 = Time.now ();
      events;
      fds = Array.of_list (fds_of_events events);
      fire =
        (fun fired ->
          if ticket <> 0 && not (Atomic.compare_and_set claimed false true) then
            []
          else (
            let l =
              List.filter (fun ev -> List.mem (ev :> event) fired) task.events
            in
            List.map (fun t -> t_of_task ?domain t) (task.handler l)));
      pinned = domain;
      ticket;
      claimed;
    }

  (* A pin names a worker that has to exist and accept the task, so a wrong one
     fails here rather than leaving a task nobody will ever take. *)
  let check_domain ?domain s t =
    match domain with
      | None -> ()
      | Some d -> (
          if (not (Atomic.get s.running)) || s.threaded then
            raise (Unknown_domain d);
          match worker_for s d with
            | Some w when w.accepts t.priority -> ()
            | _ -> raise (Unknown_domain d))

  let add ?domain s t =
    check_domain ?domain s t;
    add_t s [t_of_task ?domain t]

  let tickets = Atomic.make 1

  let add_withdrawable ?domain s t =
    check_domain ?domain s t;
    let t = t_of_task ?domain ~ticket:(Atomic.fetch_and_add tickets 1) t in
    add_t s [t];
    (* Holding the withdrawal must not keep the handler alive. *)
    let claimed = t.claimed and ticket = t.ticket in
    fun () ->
      if Atomic.compare_and_set claimed false true then
        remove_from_core s ticket
end

open Task

(** A parked computation and the means to wake it. *)
type suspension = { park : (event list -> unit) -> unit }

type _ Effect.t += Await : suspension -> event list Effect.t

let await ~priority s events =
  let events = (events :> event list) in
  Effect.perform
    (Await
       {
         park =
           (fun resume ->
             Task.add s
               {
                 priority;
                 events;
                 handler =
                   (fun e ->
                     resume e;
                     []);
               });
       })

(* The delay and the resumer race on [resumed]; a resumer withdraws the delay,
   which then does nothing if it already fired. *)
let suspend ?delay ~priority s register =
  ignore
    (Effect.perform
       (Await
          {
            park =
              (fun resume ->
                let resumed = Atomic.make false in
                let after delay =
                  {
                    priority;
                    events = [`Delay delay];
                    handler =
                      (fun _ ->
                        if Atomic.compare_and_set resumed false true then
                          resume [];
                        []);
                  }
                in
                let withdraw_delay =
                  match delay with
                    | Some delay -> Task.add_withdrawable s (after delay)
                    | None -> ignore
                in
                register (fun () ->
                    withdraw_delay ();
                    Task.add s (after 0.)));
          }))

let reschedule ?(delay = 0.) ~priority s =
  ignore (await ~priority s [`Delay delay])

(* A deep handler is part of the continuation it captures, so resuming
   reinstates it and the computation can park again. Parking registers an
   ordinary task whose handler resumes, which is why the task returns no new
   work of its own. *)
let run fn =
  let open Effect.Deep in
  Effect_utils.try_with fn ()
    {
      effc =
        (fun (type a) (e : a Effect.t) ->
          match e with
            | Await { park } ->
                Some
                  (fun (k : (a, unit) continuation) ->
                    park (fun events -> continue k events))
            | _ -> None);
    }

(* A park is handled by blocking: the calling thread waits here for what the
   computation parked on, then continues the computation itself. *)
let blocking fn =
  let open Effect.Deep in
  Effect_utils.try_with fn ()
    {
      effc =
        (fun (type a) (e : a Effect.t) ->
          match e with
            | Await { park } ->
                Some
                  (fun (k : (a, _) continuation) ->
                    let m = Mutex.create () in
                    let woken = Stdlib.Condition.create () in
                    let occurred = ref None in
                    park (fun events ->
                        Mutex.protect m (fun () ->
                            occurred := Some events;
                            Stdlib.Condition.signal woken));
                    let events =
                      Mutex.protect m (fun () ->
                          while !occurred = None do
                            Stdlib.Condition.wait woken m
                          done;
                          Option.get !occurred)
                    in
                    continue k events)
            | _ -> None);
    }

let run_task s fn =
  match s.wrapper.wrap fn with
    | exception exn ->
        let bt = Printexc.get_raw_backtrace () in
        s.on_error exn bt;
        []
    | v -> v

(** Auxiliary threads are kept parked between tasks, since a task in this class
    can be shorter than the spawn it would otherwise pay for. A worker keeps an
    even share of the budget parked: the threads a burst added beyond it exit
    once idle, and those of that share that stay unused for a sweep interval
    exit too, down to one.

    Finishing a job leads back into the queue check under the same lock, so a
    thread with work waiting never parks and is never counted idle in the window
    where a submission would pick it. *)
let aux_loop s w =
  let kept () =
    let workers = List.length s.workers in
    (Core.slots s.core + workers - 1) / workers
  in
  let retiring () = w.aux_retire > 0 && w.aux_total > 1 in
  let rec loop () =
    while
      w.aux_pending = []
      && (not (Atomic.get s.stopped))
      && w.aux_total <= kept ()
      && not (retiring ())
    do
      Condition.wait w.aux_c w.aux_m
    done;
    match w.aux_pending with
      | [] ->
          if w.aux_retire > 0 then w.aux_retire <- w.aux_retire - 1;
          w.aux_total <- w.aux_total - 1;
          Mutex.unlock w.aux_m
      | job :: rest ->
          w.aux_pending <- rest;
          w.aux_busy <- w.aux_busy + 1;
          Mutex.unlock w.aux_m;
          (* [on_error] has already seen what escapes a job: like on a domain,
             it is fatal rather than left to kill this thread. *)
          (try job ()
           with exn ->
             let bt = Printexc.get_raw_backtrace () in
             fatal s exn bt);
          Mutex.lock w.aux_m;
          w.aux_busy <- w.aux_busy - 1;
          loop ()
  in
  Mutex.lock w.aux_m;
  loop ()

(* Held under [w.aux_m]. Queued jobs count against the parked threads that
   will take them. *)
let idle_auxiliaries w =
  max 0 (w.aux_total - w.aux_busy - List.length w.aux_pending)

(** Asks the auxiliary threads of [w] that went unused since the last sweep to
    exit, keeping one. *)
let sweep_auxiliaries w =
  Mutex.protect w.aux_m (fun () ->
      let idle = idle_auxiliaries w in
      let unused = min w.aux_idle_low idle in
      w.aux_retire <- max 0 (min unused (w.aux_total - 1));
      w.aux_idle_low <- idle - w.aux_retire;
      if w.aux_retire > 0 then Condition.broadcast w.aux_c)

(** Blocking tasks run on an auxiliary systhread inside the worker's domain:
    once the task parks in a syscall it releases the runtime lock and the domain
    goes back to dispatching.

    A worker that is itself a thread already releases the lock when it parks, so
    it runs the task in place. *)
let run_blocking s w fn =
  Atomic.incr w.blocking;
  let run () =
    Fun.protect
      ~finally:(fun () ->
        Atomic.decr w.blocking;
        Core.blocking_done s.core w.index)
      (fun () -> add_t s (run_task s fn))
  in
  if s.threaded then run ()
  else begin
    Mutex.lock w.aux_m;
    w.aux_pending <- w.aux_pending @ [run];
    w.aux_idle_low <- min w.aux_idle_low (idle_auxiliaries w);
    if
      w.aux_total - w.aux_busy < List.length w.aux_pending
      && w.aux_total < Core.slots s.core
    then begin
      w.aux_total <- w.aux_total + 1;
      ignore (Thread.create (fun () -> aux_loop s w) ())
    end
    else Condition.signal w.aux_c;
    Mutex.unlock w.aux_m
  end

(** How long [stop] waits for a parked task before giving up on it. *)
let drain_timeout = 5.

(** What the core handed [w], as the handlers to run, in order. The handles are
    resolved before any of them runs, since running one takes from the core
    again. *)
let taken_tasks s w written =
  let rec decode position acc =
    if position >= written then List.rev acc
    else (
      match Slab.take s.tasks w.taken.(position) with
        | None -> List.rev acc
        | Some t ->
            let fired = fired_events t w.taken position in
            decode
              (position + 2 + Array.length t.fds)
              ((fun () -> t.fire fired) :: acc))
  in
  decode 0 []

let dispatch s w =
  let rec loop () =
    let result = Core.take s.core w.index w.taken in
    match (Core.work (result land 7), taken_tasks s w (result lsr 3)) with
      | `None, _ ->
          Core.wait s.core w.index;
          loop ()
      | `Batch, fns ->
          List.iter (fun fn -> add_t s (run_task s fn)) fns;
          loop ()
      | `One_direct, [fn] ->
          add_t s (run_task s fn);
          loop ()
      | `One_threaded, [fn] ->
          run_blocking s w fn;
          loop ()
      | `Stopped, _ -> ()
      | `Failed, _ when Atomic.get exiting -> ()
      | `Failed, _ ->
          s.on_fatal
            (Failure ("Duppy: event thread failed: " ^ Core.error s.core))
            (Printexc.get_callstack 0);
          loop ()
      | _ -> assert false
  in
  loop ()

let wake_auxiliaries s =
  List.iter
    (fun w -> Mutex.protect w.aux_m (fun () -> Condition.broadcast w.aux_c))
    s.workers

(* A lowered budget lets the auxiliary threads above it exit, and a raised one
   lets idle workers take the blocking tasks they had declined. *)
let reserve_blocking s =
  let change n =
    ignore (Core.reserve s.core n);
    wake_auxiliaries s
  in
  change 1;
  let released = Atomic.make false in
  fun () -> if Atomic.compare_and_set released false true then change (-1)

let start ?pool ?(max_blocking = 64) ?(grow_after = 1.)
    ?(idle_thread_timeout = 30.) ?log:logger s =
  if not (idle_thread_timeout > 0.) then
    invalid_arg "Duppy.start: idle_thread_timeout must be positive";
  if not (Atomic.compare_and_set s.started false true) then
    failwith "Duppy.start: scheduler already started";
  s.log <- logger;
  let every n = List.init (max 1 n) (fun _ _ -> true) in
  let accepts, initial =
    match pool with
      | Some (`Threads accepts) | Some (`Selective_domains accepts) ->
          (accepts, List.length accepts)
      | Some (`Domains n) -> (every n, max 1 n)
      | Some (`Growing (initial, n)) -> (every n, max 1 (min initial n))
      | None ->
          let n = Domain.recommended_domain_count () in
          (every n, n)
  in
  s.threaded <- (match pool with Some (`Threads _) -> true | _ -> false);
  s.selective <-
    (match pool with
      | Some (`Threads _) | Some (`Selective_domains _) -> true
      | _ -> false);
  let count = List.length accepts in
  if s.selective && count >= Sys.int_size then
    invalid_arg "Duppy.start: too many threads";
  let workers =
    List.mapi
      (fun index accepts ->
        {
          index;
          accepts;
          domain = -1;
          taken = Array.make 1024 0;
          blocking = Atomic.make 0;
          threads = Atomic.make 0;
          aux_m = Mutex.create ();
          aux_c = Condition.create ();
          aux_pending = [];
          aux_busy = 0;
          aux_total = 0;
          aux_idle_low = 0;
          aux_retire = 0;
        })
      accepts
  in
  s.workers <- List.filteri (fun index _ -> index < initial) workers;
  Core.start_growing s.core count initial max_blocking;
  (* What was submitted before the pool is ready before any worker looks. *)
  flush_pending s;
  let guard fn () =
    try fn ()
    with exn ->
      let bt = Printexc.get_raw_backtrace () in
      fatal s exn bt
  in
  (* The first worker of a domain pool is a thread on the calling domain, which
     exists anyway and collects only what it allocated itself.

     The parent reads a spawned domain's id directly, so a pin can be validated
     before the worker has run a single instruction. *)
  let spawn w =
    let run = guard (fun () -> dispatch s w) in
    if s.threaded then `Thread (Thread.create run ())
    else if w.index = 0 then begin
      w.domain <- (Domain.self () :> int);
      `Thread (Thread.create run ())
    end
    else (
      let d = Domain.spawn run in
      w.domain <- (Domain.get_id d :> int);
      `Domain d)
  in
  s.members <- List.map spawn s.workers;
  Atomic.set s.running true;
  flush_pending s;
  log s (fun () ->
      if s.threaded then Printf.sprintf "Started %d dispatch threads." count
      else
        Printf.sprintf
          "Started %d dispatch domains (up to %d) on %s, %d blocking tasks."
          initial count (Core.backend s.core) (Core.slots s.core));
  (* The core decides when to grow, from how long ready work found every worker
     busy; spawning a domain needs the runtime, so a thread of ours does it. *)
  let rec grow () =
    let index = Core.await_growth s.core grow_after in
    if index >= 0 then begin
      Mutex.protect s.grow_m (fun () ->
          if not (Atomic.get s.stopped) then begin
            let w = List.nth workers index in
            s.workers <- s.workers @ [w];
            s.members <- spawn w :: s.members;
            log s (fun () ->
                Printf.sprintf "Grew to %d dispatch domains." (index + 1))
          end);
      grow ()
    end
  in
  if initial < count then ignore (Thread.create (guard grow) ());
  let rec sweep () =
    if not (Core.sleep s.core idle_thread_timeout) then begin
      List.iter sweep_auxiliaries s.workers;
      sweep ()
    end
  in
  if (not s.threaded) && Float.is_finite idle_thread_timeout then
    ignore (Thread.create (guard sweep) ())

let least_loaded load = function
  | [] -> None
  | first :: rest ->
      Some
        (List.fold_left
           (fun best x ->
             if Atomic.get (load x) < Atomic.get (load best) then x else best)
           first rest)

(* Counted from the choice, so that two calls in a row do not pick the same
   place. *)
let counted load fn =
  Atomic.incr load;
  fun () -> Fun.protect ~finally:(fun () -> Atomic.decr load) fn

let thread ~priority s fn =
  let in_place () = ignore (Thread.create fn ()) in
  if s.threaded || not (Atomic.get s.running) then in_place ()
  else (
    match
      least_loaded
        (fun w -> w.threads)
        (List.filter (fun w -> w.accepts priority) s.workers)
    with
      | None -> in_place ()
      | Some w ->
          let job = counted w.threads fn in
          Task.add ~domain:w.domain s
            {
              priority;
              events = [`Delay 0.];
              handler =
                (fun _ ->
                  ignore (Thread.create job ());
                  []);
            })

let stop s =
  if Atomic.get s.started && not (Atomic.exchange s.stopped true) then begin
    Core.stop s.core;
    (* The core dropped the tasks it held, so nothing will ask for their
       handlers. *)
    Slab.clear s.tasks;
    wake_auxiliaries s;
    (* Let the tasks still parked on the workers finish, bounded because a
       blocking task is under no obligation to return. *)
    let deadline = Time.(now () + of_seconds drain_timeout) in
    while
      List.exists (fun w -> 0 < Atomic.get w.blocking) s.workers
      && Time.(now () < deadline)
    do
      Thread.delay 0.01
    done;
    (* A domain terminates once every thread created inside it has finished, and
       a task is free to start one that outlives it: a binding logging from its
       own thread pins the domain that ran it for good. Reaping is handed to a
       thread of our own so that waiting for one cannot hold up stopping. *)
    let join = function
      | `Domain d -> Domain.join d
      | `Thread t -> Thread.join t
    in
    Mutex.protect s.grow_m (fun () ->
        List.iter
          (fun m -> ignore (Thread.create (fun () -> join m) ()))
          s.members;
        s.members <- []);
    List.iter
      (fun fd -> try Unix.close fd with _ -> ())
      [s.wake_read; s.wake_write]
  end

module Async = struct
  (* m is used to make sure that
   * calls to [wake_up] and [stop]
   * are thread-safe. *)
  type t = { stop : bool Atomic.t; mutable fd : fd option; m : Mutex.t }

  exception Stopped

  let add ~priority (scheduler : 'a scheduler) f =
    (* A socket pair to wake up the task. See [create] for why this is not a
       pipe. *)
    let out_pipe, in_pipe = Unix_utils.socketpair () in
    Unix.set_nonblock in_pipe;
    let stop = Atomic.make false in
    let tmp = Bytes.create 1024 in
    let rec task l =
      if List.exists (( = ) (`Read out_pipe)) l then
        (* Consume data from the pipe *)
        ignore (Unix_utils.read out_pipe tmp 0 1024);
      if Atomic.get stop then begin
        begin try
          (* This interface is purely asynchronous
           * so we close both sides of the pipe here. *)
          Unix.close in_pipe;
          Unix.close out_pipe
        with _ -> ()
        end;
        []
      end
      else begin
        let delay = f () in
        let event = if delay >= 0. then [`Delay delay] else [] in
        [{ priority; events = `Read out_pipe :: event; handler = task }]
      end
    in
    let task = { priority; events = [`Read out_pipe]; handler = task } in
    add scheduler task;
    { stop; fd = Some in_pipe; m = Mutex.create () }

  (* A full socket already holds a wake-up. *)
  let signal fd =
    try ignore (Unix_utils.write fd (Bytes.of_string " ") 0 1)
    with Unix.Unix_error ((Unix.EAGAIN | Unix.EWOULDBLOCK), _, _) -> ()

  let wake_up t =
    Mutex.lock t.m;
    try
      begin match t.fd with Some fd -> signal fd | None -> raise Stopped
      end;
      Mutex.unlock t.m
    with e ->
      Mutex.unlock t.m;
      raise e

  let stop t =
    Mutex.lock t.m;
    try
      begin match t.fd with
        | Some c ->
            Atomic.set t.stop true;
            signal c
        | None -> raise Stopped
      end;
      t.fd <- None;
      Mutex.unlock t.m
    with e ->
      Mutex.unlock t.m;
      raise e
end

module type Transport_t = sig
  type t

  val sock : t -> Unix.file_descr
  val pending : t -> bool
  val read : t -> Bytes.t -> int -> int -> int
  val write : t -> Bytes.t -> int -> int -> int
end

module Unix_transport : Transport_t with type t = Unix.file_descr = struct
  type t = Unix.file_descr

  let sock s = s
  let pending _ = false
  let read = Unix_utils.read
  let write = Unix_utils.write
end

module type Io_t = sig
  type socket
  type marker = Length of int | Split of string

  type failure =
    | Io_error
    | Unix of (Unix.error * string * string * Printexc.raw_backtrace)
    | Unknown of exn * Printexc.raw_backtrace
    | Timeout
    | Too_large

  (** Raised by [read] and [write]. On a read, whatever had been read before the
      failure is left in the handle's [data]. *)
  exception Error of failure

  (** [data] holds what a read consumed past its marker, which the next read on
      the same socket picks up. *)
  type 'a handle = {
    scheduler : 'a scheduler;
    socket : socket;
    mutable data : string;
  }

  val handle : 'a scheduler -> socket -> 'a handle

  (** [read ?timeout ?deadline ?max_size ~priority h marker] returns the data up
      to [marker], parking until enough has arrived, or fails with [Too_large]
      once more than [max_size] bytes are held without it.

      [timeout] bounds each wait, [deadline] (a [Unix.gettimeofday] time) the
      call. *)
  val read :
    ?timeout:float ->
    ?deadline:float ->
    ?max_size:int ->
    priority:'a ->
    'a handle ->
    marker ->
    string

  val write :
    ?timeout:float ->
    ?offset:int ->
    ?length:int ->
    priority:'a ->
    'a handle ->
    Bytes.t ->
    unit
end

module MakeIo (Transport : Transport_t) : Io_t with type socket = Transport.t =
struct
  type socket = Transport.t
  type marker = Length of int | Split of string

  type failure =
    | Io_error
    | Unix of (Unix.error * string * string * Printexc.raw_backtrace)
    | Unknown of exn * Printexc.raw_backtrace
    | Timeout
    | Too_large

  exception Error of failure

  type 'a handle = {
    scheduler : 'a scheduler;
    socket : socket;
    mutable data : string;
  }

  let handle scheduler socket = { scheduler; socket; data = "" }

  (** A [Split] pattern must match within [split_lookback + 1] bytes, as line
      endings do: a search after new data starts that far before it. *)
  let split_lookback = 16

  (** Split a buffer at [marker], skipping markers at its start, or [None] while
      the marker has not arrived; [searched] is the length already searched in
      vain. *)
  let matcher = function
    | Split r ->
        let rex = Pcre.regexp r in
        let text_start = ref 0 in
        fun ~searched buffer ->
          let from = max !text_start (searched - split_lookback) in
          let tail = Buffer.sub buffer from (Buffer.length buffer - from) in
          let rec find pos =
            match Re.exec_opt ~pos rex tail with
              | None -> None
              | Some group ->
                  let start, stop = Re.Group.offset group 0 in
                  if from + start = !text_start && stop > start then (
                    text_start := from + stop;
                    find stop)
                  else
                    Some
                      ( Buffer.sub buffer !text_start
                          (from + start - !text_start),
                        String.sub tail stop (String.length tail - stop) )
          in
          find 0
    | Length n ->
        fun ~searched:_ buffer ->
          if n <= Buffer.length buffer then
            Some
              ( Buffer.sub buffer 0 n,
                Buffer.sub buffer n (Buffer.length buffer - n) )
          else None

  (** The delay of the next wait: the per-wait [timeout], shortened to what is
      left before [deadline]. *)
  let next_delay ?timeout ?deadline () =
    let remaining =
      Option.map
        (fun deadline -> Float.max 0. (deadline -. Unix.gettimeofday ()))
        deadline
    in
    match (timeout, remaining) with
      | None, None -> None
      | Some d, None | None, Some d -> Some d
      | Some t, Some r -> Some (Float.min t r)

  let await_readable ?timeout ?deadline ~priority h socket =
    match next_delay ?timeout ?deadline () with
      | None -> ignore (await ~priority h.scheduler [`Read socket])
      | Some d ->
          let fired = await ~priority h.scheduler [`Read socket; `Delay d] in
          if List.mem (`Delay d) fired then raise (Error Timeout)

  let read ?timeout ?deadline ?max_size ~priority h marker =
    let length = 1024 in
    let buffer = Buffer.create length in
    let buf = Bytes.make length ' ' in
    Buffer.add_string buffer h.data;
    h.data <- "";
    let socket = Transport.sock h.socket in
    let take = matcher marker in
    let fail failure =
      h.data <- Buffer.contents buffer;
      raise (Error failure)
    in
    let too_large () =
      match max_size with Some n -> Buffer.length buffer > n | None -> false
    in
    let rec loop searched =
      match take ~searched buffer with
        | Some (s, rem) ->
            h.data <- rem;
            s
        | None when too_large () -> fail Too_large
        | None ->
            let searched = Buffer.length buffer in
            if not (Transport.pending h.socket) then (
              try await_readable ?timeout ?deadline ~priority h socket
              with Error failure -> fail failure);
            let n =
              try Transport.read h.socket buf 0 length with
                | Unix.Unix_error (x, y, z) ->
                    fail (Unix (x, y, z, Printexc.get_raw_backtrace ()))
                | e -> fail (Unknown (e, Printexc.get_raw_backtrace ()))
            in
            if n <= 0 then fail Io_error;
            Buffer.add_subbytes buffer buf 0 n;
            loop searched
    in
    loop 0

  let write ?timeout ?(offset = 0) ?length ~priority h data =
    let len = match length with Some len -> len | None -> Bytes.length data in
    let socket = Transport.sock h.socket in
    let events, timed_out =
      match timeout with
        | None -> ([`Write socket], fun _ -> false)
        | Some t -> ([`Write socket; `Delay t], List.mem (`Delay t))
    in
    (* Win32 blocks on a blocking socket rather than accepting a partial write,
       and does not report writability while the socket still has room: there
       the socket goes non-blocking and we write as much as it takes. *)
    let win32 = Sys.os_type = "Win32" in
    let restore () = if win32 then Unix.clear_nonblock socket in
    let fail failure =
      restore ();
      raise (Error failure)
    in
    let wait () =
      let fired = await ~priority h.scheduler events in
      if timed_out fired then fail Timeout
    in
    if win32 then Unix.set_nonblock socket;
    let rec loop pos =
      if pos < len then begin
        if not win32 then wait ();
        let n =
          try Transport.write h.socket data pos (len - pos) with
            | Unix.Unix_error (Unix.EWOULDBLOCK, _, _) when win32 ->
                wait ();
                -1
            | Unix.Unix_error (x, y, z) ->
                fail (Unix (x, y, z, Printexc.get_raw_backtrace ()))
            | e -> fail (Unknown (e, Printexc.get_raw_backtrace ()))
        in
        if n = 0 then fail Io_error;
        loop (pos + max 0 n)
      end
    in
    loop offset;
    restore ()
end

module Io : Io_t with type socket = Unix.file_descr = MakeIo (Unix_transport)

module Condition = struct
  type t = {
    mutex : Mutex.t;
    changed : Stdlib.Condition.t;
    parked : (unit -> unit) list Atomic.t;
  }

  let create () =
    {
      mutex = Mutex.create ();
      changed = Stdlib.Condition.create ();
      parked = Atomic.make [];
    }

  let signal c =
    Mutex.protect c.mutex (fun () -> Stdlib.Condition.broadcast c.changed);
    List.iter (fun resume -> resume ()) (Atomic.exchange c.parked [])

  let rec remember c resume =
    let parked = Atomic.get c.parked in
    if not (Atomic.compare_and_set c.parked parked (resume :: parked)) then
      remember c resume

  let block c ready =
    Mutex.protect c.mutex (fun () ->
        while not (ready ()) do
          Stdlib.Condition.wait c.changed c.mutex
        done)

  (* The resumer is remembered before the condition is checked again: a signal
     sent in between either finds it or is seen by the check. *)
  let park ~priority s c ready =
    while not (ready ()) do
      suspend ~priority s (fun resume ->
          let resumed = Atomic.make false in
          let resume () =
            if Atomic.compare_and_set resumed false true then resume ()
          in
          remember c resume;
          if ready () then resume ())
    done

  let wait ~priority s c ready =
    try park ~priority s c ready
    with Effect.Unhandled (Await _) -> block c ready
end
