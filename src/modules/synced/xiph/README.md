# ocaml-xiph

> [!WARNING]
> This repository is read-only. All changes must be made in
> [savonet/liquidsoap](https://github.com/savonet/liquidsoap) under
> `src/modules/synced/xiph/` and will be mirrored here automatically.

[![GitHub license](https://img.shields.io/github/license/savonet/ocaml-xiph)](https://github.com/savonet/ocaml-xiph/blob/main/LICENSE)
[![CI](https://github.com/savonet/ocaml-xiph/workflows/CI/badge.svg)](https://github.com/savonet/ocaml-xiph/actions)
[![GitHub release](https://img.shields.io/github/v/release/savonet/ocaml-xiph)](https://github.com/savonet/ocaml-xiph/releases)

OCaml bindings to the [Xiph.Org](https://xiph.org/) audio codecs: **Vorbis**, **Opus**
and **FLAC** in chained **Ogg** streams, and native **FLAC**. Samples are arrays of
floats, one per channel. OCaml 5.2 or later is needed.

## Packages

| Package  | Modules            | What it does                                                |
| -------- | ------------------ | ----------------------------------------------------------- |
| `ogg`    | `Ogg`              | writes and reads chained Ogg streams, with exact seeking    |
| `vorbis` | `Vorbis`           | Vorbis in Ogg, with libvorbis                               |
| `opus`   | `Opus`             | Opus in Ogg, with libopus                                   |
| `flac`   | `Flac`, `Flac_ogg` | native FLAC, and FLAC in Ogg if `ogg` is there (`flac.ogg`) |

## Installation

The recommended way is via [opam](https://opam.ocaml.org/):

```sh
opam install ogg vorbis opus flac
```

To install the latest development version directly from this repository:

```sh
opam install .
```

## Example

```ocaml
let encoder =
  Vorbis.encoder
    { channels = 2; sample_rate = 44100; bitrate = Quality 0.4 }

let write output samples =
  let writer = Ogg.Writer.create encoder in
  let length = Array.length samples.(0) in
  Ogg.Writer.start_link writer [("TITLE", "First")];
  output_string output (Ogg.Writer.encode writer samples 0 length).data;
  (* The same stream goes on with another title. *)
  Ogg.Writer.start_link writer [("TITLE", "Second")];
  output_string output (Ogg.Writer.encode writer samples 0 length).data;
  output_string output (Ogg.Writer.finish writer).data

let read file play =
  let seekable =
    Some
      { Ogg.seek = seek_in file; length = (fun () -> in_channel_length file) }
  in
  let reader =
    Ogg.Reader.create
      ~decoders:[Vorbis.decoder; Opus.decoder; Flac_ogg.decoder]
      { read = input file; seekable }
  in
  let rec next () =
    match Ogg.Reader.read reader with
      | Link { codec; sample_rate; _ } ->
          Printf.printf "%s at %d Hz\n" codec sample_rate;
          next ()
      | Audio samples ->
          play samples;
          next ()
      | Gap _ | Skipped _ -> next ()
      | End -> ()
  in
  next ()
```

## Building from source

```sh
dune build
```

The tests need all the libraries, and the `ffmpeg`, `flac` and `sox` programs:

```sh
dune build @xiph_citest
```

What the bindings promise, and why, is in [spec](spec/README.md).

## Documentation

[API documentation](https://www.liquidsoap.info/ocaml-xiph/)

## License

LGPL-2.1-only — see [COPYING](COPYING).
