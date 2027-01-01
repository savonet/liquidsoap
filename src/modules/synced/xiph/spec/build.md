# Build and packages

## 1. Packages

Six opam packages at one shared version: `ogg`, `vorbis`, `opus`, `speex`,
`theora`, `flac`. They live in one repository, are released together, and are
mirrored out of a larger tree where they are also built in place.

| Package  | C library package              | On `ogg`                 | OCaml at least |
| -------- | ------------------------------ | ------------------------ | -------------- |
| `ogg`    | `conf-libogg`                  |                          | 4.08           |
| `vorbis` | `conf-libvorbis`               | same version             | 4.03           |
| `opus`   | `conf-libogg`, `conf-libopus`  | same version             | 4.08           |
| `speex`  | `conf-libogg`, `conf-libspeex` | same version             | 4.07           |
| `theora` | `conf-libtheora`               | same version             | not stated     |
| `flac`   | `conf-libflac`                 | optional, 1.1.0 or later | 4.03           |

All depend on `conf-pkg-config`, `dune` and `dune-configurator`. `flac.ogg` and
`flac.decoder` are built only when `ogg` is there.

CI of the standalone repository builds on macOS and Ubuntu 24.04 with OCaml
4.14.2 and 5.2.0. The dune language is 3.23.

## 2. Detection

One program decides, for each name, whether its C libraries are available, and
with which flags:

| Name       | pkg-config packages           |
| ---------- | ----------------------------- |
| `ogg`      | `ogg`                         |
| `vorbis`   | `vorbis vorbisfile vorbisenc` |
| `opus`     | `opus ogg`                    |
| `speex`    | `speex ogg`                   |
| `theora`   | `theoradec theoraenc`         |
| `flac`     | `flac`                        |
| `flac_ogg` | `ogg flac`                    |

1. Choose the build context: the value of `LIQUIDSOAP_DUNE_TARGET` if set,
   otherwise the dune context name passed as `--context`. Replace every `.` in
   it by `_`.
2. If `PKG_CONFIG_PATH_<context>` is set, it replaces `PKG_CONFIG_PATH`. If
   `PKG_CONFIG_<context>` is set, it replaces `PKG_CONFIG`, the program to run.
3. If the name is in `LIQUIDSOAP_MINIMAL_EXCLUDE_DEPS`, a space-separated list,
   it is unavailable.
4. Otherwise ask pkg-config for all the packages in one query. Any failure,
   including a missing pkg-config, makes the name unavailable.
5. Write three files: `<name>_available` with `true` or `false`, and the compile
   and link flags as S-expressions, empty when unavailable.

Detection runs again on every build, because its inputs are outside the build
system's view. No minimum version of a C library is checked.

A library is enabled only when its name is available. A library that depends on
one that is not enabled is skipped silently.

The root of the build prints a summary of what was found.

## 3. Installation

Installing a package whose C library is missing fails with
`Error: <name> C library not found via pkg-config.`, unless
`LIQUIDSOAP_INSTALL_NO_OPTIONAL_FAIL` is `true`, in which case an empty package
is installed.

The `ogg` package installs one C header, `ocaml-ogg.h`, with the accessors and
conversions of [binding-contract.md §1](binding-contract.md#1-scope).

## 4. Byte order

`opus` and `flac` need the machine's byte order at compile time. A helper
program is compiled, run, and writes `BIGENDIAN` in a header. It runs on the
build machine, so the answer is the build machine's (finding G8).

## 5. C standard and flags

The project does not use dune's default C and C++ flags. Only pkg-config's
flags are passed.
