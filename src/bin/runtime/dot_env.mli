(** Add the variables of the [.env] of a directory to the environment, when
    there is one, and return their names. Those already set are kept, and so is
    the first of two lines setting the same one.

    Other programs use this file too, so lines that are not [NAME=VALUE] are
    ignored. Values can be quoted, and are not expanded. Raises [Sys_error] when
    the file cannot be read. *)
val load : string -> string list
