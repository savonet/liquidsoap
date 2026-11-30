(** Adds a source to a clock's pending sources, once. *)
val add_pending : State.clock -> State.source -> unit

val attach : State.t -> State.source -> unit
val detach : State.t -> State.source -> unit

(** [attach] for a source attached before: its next activation is not counted
    towards the leak warning. *)
val reattach : State.t -> State.source -> unit

(** Applies the queued removals. Only whoever ticks the clock calls this. *)
val apply_removals : State.clock -> State.streaming -> unit

(** The source error rule of spec/clock.md §11. *)
val source_error :
  State.clock -> State.streaming -> State.source -> (unit -> unit) -> unit

(** Activates every pending source, each under the source error rule. *)
val activate : State.clock -> State.streaming -> unit
