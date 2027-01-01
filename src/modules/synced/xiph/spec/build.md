# Build and packages

## 1. Packages

Four opam packages at one shared version: `ogg`, `vorbis`, `opus`, `flac`. They live in
one repository and are released together. They are also built in place inside a larger
tree, so nothing here may depend on a path outside this directory.

| Package  | C library package | On `ogg`                            |
| -------- | ----------------- | ----------------------------------- |
| `ogg`    | `conf-libogg`     |                                     |
| `vorbis` | `conf-libvorbis`  | same version                        |
| `opus`   | `conf-libopus`    | same version                        |
| `flac`   | `conf-libflac`    | optional; same version when present |

- All need OCaml 5.2 or later, `conf-pkg-config`, `dune` and `dune-configurator`.
- `flac.ogg` is built when `ogg` is there.

Minimum C library versions, checked at detection:

| Library   | Version | Needed for                                                         |
| --------- | ------- | ------------------------------------------------------------------ |
| libogg    | any     | only its page checksum is used                                     |
| libvorbis | 1.3.6   | a fix for writing out of bounds on hostile streams (CVE-2018-5146) |
| libopus   | 1.3     | phase inversion control                                            |
| libFLAC   | 1.4.0   | encoding 32 bits per sample                                        |

## 2. Detection

For each C library, one query to pkg-config decides whether it is there, in the version
required, and with which flags.

1. The build context is `LIQUIDSOAP_DUNE_TARGET` if set, otherwise dune's context name,
   with every `.` replaced by `_`.
2. `PKG_CONFIG_PATH_<context>` replaces `PKG_CONFIG_PATH`, and `PKG_CONFIG_<context>` the
   program to run, when set. This is how a cross build finds the target's libraries.
3. A name in `LIQUIDSOAP_MINIMAL_EXCLUDE_DEPS`, a space-separated list, is unavailable.
4. A failure, a missing pkg-config included, makes the library unavailable. The reason is
   kept, and a version too old is told apart from an absence.

Detection runs on every build, as its inputs are out of the build system's view.

- A library is enabled only when its C library is available. The root of the build prints
  what was found, what was not, and why.
- **A skipped library must be noticed.** Installing a package whose C library is missing
  MUST fail with that reason, unless `LIQUIDSOAP_INSTALL_NO_OPTIONAL_FAIL` is `true`. CI
  MUST check that each library it expects was built.

## 3. Cross-compilation

Nothing is found out by running a program built for the target, nor taken from the build
machine. Byte order is never asked ([binding-contract.md §9.1](binding-contract.md#91-byte-order)).

## 4. Flags

Flags are pkg-config's, and those needed for warnings. Every library a stub uses is
declared, the OCaml thread library included.

## 5. CI

Linux and macOS, with OCaml 5.2 and the latest release. One job runs the suite under an
address sanitizer.
