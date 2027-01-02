(** A decoder's input, and windows over it.

    A {!window} is a run of bytes of the input, starting at {!offset}. It grows
    by {!fill} or {!ensure}, and shrinks from its start by {!drop}. An exception
    of the input passes through them with the window unchanged, so the same call
    can be made again. Several windows can be open on one {!source}. *)

type seekable = { seek : int -> unit; length : unit -> int }
type t = { read : bytes -> int -> int -> int; seekable : seekable option }

exception Not_seekable

type source

val source : t -> source
val can_seek : source -> bool

(** Raises [Not_seekable]. *)
val length : source -> int

type window

val window : source -> window

(** Bytes held. *)
val available : window -> int

(** Place in the input of the first byte held. *)
val offset : window -> int

val get : window -> int -> int

(** [peek window f] is [f bytes first count] on the bytes held, without a copy.
*)
val peek : window -> (bytes -> int -> int -> 'a) -> 'a

val sub : window -> int -> int -> string

(** [index window from char] is the next place of [char] in the bytes held. *)
val index : window -> int -> char -> int option

val drop : window -> int -> unit

(** Empties the window and places it. The input is moved by the next read. *)
val goto : window -> int -> unit

(** Reads once. False when the input has ended, which is remembered. *)
val fill : window -> bool

(** Reads until that many bytes are held. False when the input ends before. *)
val ensure : window -> int -> bool
