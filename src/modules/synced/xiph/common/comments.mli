(** Vorbis comments, as every codec here carries them. *)

type t = (string * string) list

(** The most a block takes, in bytes. It is FLAC's limit. *)
val max_size : int

(** The comments a block can hold, in order, and the keys of the others: those
    not valid, and those that do not fit after the ones before them. *)
val writable : t -> t * string list

(** Raises [Invalid_comment], with the key at fault. *)
val check : t -> unit

(** The [KEY=value] strings. *)
val entries : t -> string list

(** Vendor, count and entries, without what each codec puts around them. *)
val serialize : vendor:string -> t -> string

(** [parse data offset] is the vendor and the comments. It never fails: what was
    read before the damage is returned. *)
val parse : string -> int -> string * t
