(** Packages loaded by [%package "name"], which [liq_pkg.json] declares.

    Linking this module implements {!Hooks.package_script}. The main program
    calls {!set_script} before loading the script, which fails if a package is
    not installed. Only {!add} and {!install_all} install packages.

    Protocol [foo] is the command [liquidsoap-package-foo ADDRESS DIRECTORY]. It
    fills the empty directory with the package, [main.liq] included, and prints
    what goes in the lock file: [{"url": "foo:...", "checksum": "..."}]. The
    next time it is given this URL, and must print the same checksum.

    [file:] has no command: the package is used where it is. A relative path
    starts from the directory of the script or package that needs it.

    Each package is stored once by URL and checksum, in [packages/ID] of the
    user or system directory of {!Cache}. Several versions of a package are
    there side by side. Each package has its own names: those of its
    [liq_pkg.json].

    The lock file next to the script covers nested packages too. *)

(** [liq_pkg.json] and [liq_lock.json] are next to this script, or in the
    current directory without a script. *)
val set_script : string -> unit

(** Fetch a package even if it is already installed, lock it and print what it
    is on the standard error. It is also declared in [liq_pkg.json], with the
    name that it gives itself unless [name] is set. [load] is given the
    [%package] line for it, which is then returned. If it raises, both files are
    put back as they were. Raises [Failure] with a message for the user. *)
val add : ?name:string -> load:(string -> unit) -> string -> string

(** Install what the [liq_pkg.json] of the current directory declares, and what
    these packages need. The versions are those of the lock file, which gets the
    missing ones. [load] and errors are as in {!add}, but the packages installed
    before an error stay. *)
val install_all : load:(string -> unit) -> unit

(** Remove the packages of the user, and return their directories. *)
val clear : unit -> string list

(** Names in the [liq_pkg.json] next to the script that it has not loaded. *)
val unused : unit -> string list
