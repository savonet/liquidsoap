(** Quoting of one literal argument for the shell that runs commands:
    [/bin/sh -c] on POSIX, [cmd.exe /c] on Windows (see [Unix.open_process]).
    [argument] picks the variant for the current platform and backs
    [process.quote]; [posix] and [win32] are exposed for tests on any OS, and
    [win32] raises [Unquotable] on a character [cmd.exe] cannot carry. *)

exception Unquotable of string

val posix : string -> string

(** MSVCRT quoting with every [cmd.exe] meta-character escaped by [^], so that
    the program receives the input as one argument after one [cmd.exe] parse.
    Raises [Unquotable] on NUL, CR or LF. *)
val win32 : string -> string

val argument : string -> string
