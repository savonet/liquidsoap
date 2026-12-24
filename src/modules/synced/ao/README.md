# ocaml-ao

> [!WARNING]
> This repository is read-only. All changes must be made in
> [savonet/liquidsoap](https://github.com/savonet/liquidsoap) under
> `src/modules/synced/ao/` and will be mirrored here automatically.

OCaml bindings for [libao](https://xiph.org/ao/), a cross-platform audio output library.

Please read the COPYING file before using this software.

## Prerequisites

- OCaml >= 4.14
- libao (e.g. `apt install libao-dev` or `brew install libao`)
- dune >= 3.23

## Installation

Via `opam`:

```
$ opam install ao
```

## Building from source

```
$ dune build
$ dune install
```

## Contact

contact@liquidsoap.info
