(** Packages loaded by [%package "protocol:address"].

    Linking this module implements {!Hooks.package_script}: an installed package
    is read from disk, and a missing one is fetched when {!auto_install} is set.
    The main program calls {!set_script} before loading the script, and {!add}
    for [--add-package].

    Protocol [foo] is the command [liquidsoap-package-foo ADDRESS DIRECTORY]. It
    fills the empty directory with the package, [main.liq] included, and prints
    the address that always gives this content. *)

(** Whether a missing package is fetched. Initially set from
    [$LIQ_AUTO_INSTALL_PACKAGES]. *)
val auto_install : bool ref

(** Packages are installed next to this script, unless [$LIQ_PACKAGES_DIR] is
    set. Without a script, they go in the current directory. *)
val set_script : string -> unit

(** Fetch a package and return the [%package] line for it. Raises [Failure] with
    a message for the user. *)
val add : string -> string
