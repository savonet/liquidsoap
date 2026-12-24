# ocaml-samplerate

> [!WARNING]
> This repository is read-only. All changes must be made in
> [savonet/liquidsoap](https://github.com/savonet/liquidsoap) under
> `src/modules/synced/samplerate/` and will be mirrored here automatically.

OCaml bindings for [libsamplerate](http://libsndfile.github.io/libsamplerate/), a library for converting the sample rate of audio.

Please read the COPYING file before using this software.

## Prerequisites

- OCaml >= 4.14
- libsamplerate (e.g. `apt install libsamplerate0-dev` or `brew install libsamplerate`)
- dune >= 3.23

## Installation

Via `opam`:

```
$ opam install samplerate
```

## Building from source

```
$ dune build
$ dune install
```

## Contact

contact@liquidsoap.info
