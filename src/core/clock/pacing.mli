val wanted_animator :
  State.clock -> State.streaming -> [> `Task | `Thread ] * string

type _ Effect.t +=
  | Context : State.clock list Effect.t
  | Hop : Status.animator -> unit Effect.t

(** The clocks whose ticks run the calling computation, innermost first. *)
val context : unit -> State.clock list

(** Whether the calling code runs inside the loop of this clock, which for a
    sub-clock is that of a clock above it. *)
val animating : State.clock -> bool

(** Applies the sync source changes, then switches and changes animator if due:
    spec/pacing.md §3. *)
val pacing_point : State.clock -> State.streaming -> unit

(** What follows a tick: stop check, rest or lateness, time box. *)
val between_ticks : State.clock -> State.streaming -> unit
