(** Add the variables of the [.env] of a directory to the environment, when
    there is one, and return their names. Those already set are kept, and so is
    the first of two lines setting the same one.

    Other programs use this file too, so what is not [NAME=VALUE] is ignored.
    Variables in values are not expanded. Raises [Sys_error] when the file
    cannot be read. *)
val load : string -> string list

(** The environment without what {!load} added. Used to restart liquidsoap,
    which then reads the file again. *)
val environment : unit -> string array
