(** Packages loaded by [%package "name"] and [%package "protocol:address"].

    Linking this module implements {!Hooks.package_script}. The main program
    sets {!install_mode} and calls {!set_script} before loading the script, and
    calls {!add} for [--add-package].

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

(** What to do with a package that is not installed:

    - [`Never]: fail.
    - [`Locked]: install it if it is in the lock file. This is the initial value
      when [$LIQ_AUTO_INSTALL_PACKAGES] is true.
    - [`Always]: install it, and write the lock file. *)
val install_mode : [ `Never | `Locked | `Always ] ref

(** [liq_pkg.json] and [liq_lock.json] are next to this script, or in the
    current directory without a script. *)
val set_script : string -> unit

(** Where these files are. *)
val script_dir : unit -> string

(** Fetch a package even if it is already installed, lock it and print what it
    is on the standard error. With a name, it is also declared in
    [liq_pkg.json]. [load] is given the [%package] line for it, which is then
    returned. If it raises, both files are put back as they were. Raises
    [Failure] with a message for the user. *)
val add : ?name:string -> load:(string -> unit) -> string -> string

(** Remove the packages of the user, and return their directories. *)
val clear : unit -> string list

(** Names in the [liq_pkg.json] next to the script that it has not loaded. *)
val unused : unit -> string list
