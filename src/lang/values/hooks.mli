(* Language essentials *)

type log =
  < f : 'a. int -> ('a, unit, string, unit) format4 -> 'a
  ; critical : 'a. ('a, unit, string, unit) format4 -> 'a
  ; severe : 'a. ('a, unit, string, unit) format4 -> 'a
  ; important : 'a. ('a, unit, string, unit) format4 -> 'a
  ; info : 'a. ('a, unit, string, unit) format4 -> 'a
  ; debug : 'a. ('a, unit, string, unit) format4 -> 'a >

(** What the language leaves to whoever links it: one implementation each, and a
    stand-in where there is none. *)
type 'a t

val get : 'a t -> 'a

(** Raises [Failure] if the hook already has an implementation. *)
val implement : 'a t -> 'a -> unit

val fallback : 'a t -> 'a -> unit
val make_log : (string list -> log) t
val log : string list -> log
val liq_libs_dir : (unit -> string) t

(** The script to load for a [%package]. [packages] are the scripts returned for
    the packages that contain it, innermost first. Raises [Failure] with a
    message for the user when there is none. *)
val package_script : (packages:string list -> string -> string) t

(** A fast 64-bit hash over a stream of bytes: [update s off len] feeds a slice,
    [digest ()] returns the hash of everything fed so far. The cache uses it to
    check its files, and reports every access as an error in a process with no
    implementation. *)
type hasher = { update : string -> int -> int -> unit; digest : unit -> int64 }

val hasher : (unit -> hasher) t

(** A number that differs between builds of the running program, stable for the
    life of a process. The cache stamps it on every file, so an entry is only
    read back by the build that wrote it. *)
val build_id : (unit -> int64) t

val log_path : string option ref

(* Media-specific dependencies. *)

val eval_check : (env:(string * Value.t) list -> tm:Term.t -> Value.t -> unit) t

type encoder_params =
  [ `Anonymous of string | `Encoder of encoder | `Labelled of string * Value.t ]
  list

and encoder = string * encoder_params

val make_encoder : (pos:Pos.Option.t -> encoder -> Value.t) t
val type_of_encoder : (pos:Pos.Option.t -> Term.encoder -> Type.t) t

(* Whether this build can encode the default format of a name. *)
val encoder_available : (string -> bool) t

val mk_source_ty :
  (?pos:Term.parsed_pos -> string -> Parsed_term.source_annotation -> Type.t) t

val mk_clock_ty : (?pos:Term.parsed_pos -> unit -> Type.t) t
val source_methods_t : (unit -> Type.t) t
val getpwnam : (string -> Unix.passwd_entry) ref
