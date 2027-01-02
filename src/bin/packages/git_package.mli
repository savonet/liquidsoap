(** What [liquidsoap-package-git] and [liquidsoap-package-github] share.

    Their address is [LOCATION#KEY=VALUE&KEY=VALUE]. At most one of [tag],
    [branch], [commit] and [ref] says what to fetch, by default what the
    repository does. [path] is the directory of the package in the repository.
*)

(** Run the command of a protocol. [url] returns the git URL of a location, or
    an error for the user. *)
val run : protocol:string -> url:(string -> (string, string) result) -> unit
