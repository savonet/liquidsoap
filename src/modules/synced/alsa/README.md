# ocaml-alsa

> [!WARNING]
> This repository is read-only. All changes must be made in
> [savonet/liquidsoap](https://github.com/savonet/liquidsoap) under
> `src/modules/synced/alsa/` and will be mirrored here automatically.

OCaml bindings for [ALSA](https://www.alsa-project.org/), the Advanced Linux Sound Architecture.

Please read the COPYING file before using this software.

## Prerequisites

- OCaml >= 4.14
- ALSA (e.g. `apt install libasound2-dev`), Linux only
- dune >= 3.23

## Installation

Via `opam`:

```
$ opam install alsa
```

## Building from source

```
$ dune build
$ dune install
```

## Contact

contact@liquidsoap.info
