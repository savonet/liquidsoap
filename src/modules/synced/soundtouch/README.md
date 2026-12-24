# ocaml-soundtouch

> [!WARNING]
> This repository is read-only. All changes must be made in
> [savonet/liquidsoap](https://github.com/savonet/liquidsoap) under
> `src/modules/synced/soundtouch/` and will be mirrored here automatically.

OCaml bindings for [SoundTouch](https://www.surina.net/soundtouch/), a library for changing the tempo, pitch and playback rate of audio.

Please read the COPYING file before using this software.

## Prerequisites

- OCaml >= 4.14
- SoundTouch (e.g. `apt install libsoundtouch-dev` or `brew install sound-touch`)
- dune >= 3.23

## Installation

Via `opam`:

```
$ opam install soundtouch
```

## Building from source

```
$ dune build
$ dune install
```

## Contact

contact@liquidsoap.info
