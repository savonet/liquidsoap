(** The two files that go with packages. Functions raise [Failure] with a
    message for the user. *)

(** [liq_pkg.json], written by people, next to a script or at the root of a
    package:

    {v
    {
      "name": "foo",
      "description": "...",
      "version": "1.0.0",
      "license": "GPL-2.0-or-later",
      "author": "Name <email>",
      "liquidsoap": { "min": "2.5.0", "max": "2.6" },
      "packages": {
        "foo": "github:user/foo#tag=v1.0.0",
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

  (** The name that the package gives itself, as it wrote it. *)
  val name : t -> string option

  (** What the package says about itself, as lines to print. *)
  val summary : t -> string list

  (** Set the source of a package in the file of a directory, created if need
      be. What else the file says is kept, but numbers are only kept with the
      precision that liquidsoap prints them with. *)
  val declare : dir:string -> name:string -> string -> unit
end

(** [liq_lock.json], written by liquidsoap next to the script: what the source
    of each package designated when it was installed. *)
module Lock : sig
  (** [url] is what to install the next time, and [checksum] tells whether it is
      still the same. *)
  type resolved = { url : string; checksum : string option }

  (** Path of the file in a directory. *)
  val path : string -> string

  (** Read [{"url": "...", "checksum": "..."}]. Raises [Failure]. *)
  val parse : Json.t -> resolved

  val find : dir:string -> string -> resolved option
  val add : dir:string -> string -> resolved -> unit
end

(** Read a file, without its byte order mark. Raises [Sys_error]. *)
val read_text : string -> string

(** Run a function, and put these files back as they were if it raises. *)
val restore_on_failure : string list -> (unit -> 'a) -> 'a
