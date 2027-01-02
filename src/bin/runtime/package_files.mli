(** The two files that go with packages. Functions raise [Failure] with a
    message for the user. *)

(** [liq_pkg.json], written by people, next to a script or at the root of a
    package:

    {v
    {
      "title": "...",
      "description": "...",
      "version": "1.0.0",
      "liquidsoap": { "min": "2.5.0", "max": "2.6" },
      "packages": {
        "foo": "git:github.com/user/foo@v1.0.0",
        "bar": { "src": "git:...", "skipCompatibilityCheck": true }
      }
    }
    v}

    Every field is optional. Unknown ones are ignored, so that some can be added
    later. *)
module Info : sig
  type dependency = { src : string; skip_compatibility_check : bool }
  type t

  (** Path of the file in a directory. *)
  val path : string -> string

  (** Read the file of a directory. It may not exist. *)
  val load : string -> t

  (** [None] when this version of liquidsoap is supported, or else what is
      needed. *)
  val unsupported : t -> string option

  (** The packages that [%package "name"] designates, by name. *)
  val packages : t -> (string * dependency) list

  (** Title, version and description, when there are any. *)
  val summary : t -> string option

  (** Set the source of a package in the file of a directory, created if need
      be. What else the file says is kept. *)
  val declare : dir:string -> name:string -> string -> unit
end

(** [liq_lock.json], written by liquidsoap next to the script: what the source
    of each package designated when it was installed. *)
module Lock : sig
  val find : dir:string -> string -> string option
  val add : dir:string -> string -> string -> unit
end
