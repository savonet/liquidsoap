# OCaml Xiph bindings: as-built specification

What the bindings do today, read from the code. It describes and does not
judge: what looks wrong is in [findings.md](findings.md), and the text here
points to an entry as "finding D1".

This is the snapshot the normative specification is written from. It is
self-contained: everything that specification needs is in this directory.

## Scope

In: the libraries below, their build-time detection, their packages, and their
tests.

Out: the example programs, except as tests, and the applications built on the
bindings.

| Package  | Library       | Binds                                  | Document                   |
| -------- | ------------- | -------------------------------------- | -------------------------- |
| `ogg`    | `ogg`         | libogg                                 | [ogg.md](ogg.md)           |
| `ogg`    | `ogg.decoder` | nothing (pure OCaml demuxer)           | [demuxer.md](demuxer.md)   |
| `vorbis` | `vorbis`      | libvorbis, libvorbisenc, libvorbisfile | [vorbis.md](vorbis.md)     |
| `opus`   | `opus`        | libopus, libogg                        | [opus.md](opus.md)         |
| `speex`  | `speex`       | libspeex, libogg                       | [speex.md](speex.md)       |
| `theora` | `theora`      | libtheoradec, libtheoraenc             | [theora.md](theora.md)     |
| `flac`   | `flac`        | libFLAC                                | [flac.md](flac.md)         |
| `flac`   | `flac.ogg`    | libFLAC, libogg                        | [flac-ogg.md](flac-ogg.md) |

Each codec package also has a `<codec>.decoder` library that plugs the codec
into the demuxer; it is §10 of the codec's document.

The reader is someone implementing the bindings again in OCaml and C against
the C libraries' public API, without seeing this code.

## Reading order

| #   | Document                                   | Owns                                                                                       |
| --- | ------------------------------------------ | ------------------------------------------------------------------------------------------ |
| 1   | [binding-contract.md](binding-contract.md) | What the libraries share: values, ownership, errors, locking, comments, the section layout |
| 2   | [build.md](build.md)                       | Packages, detection, cross-compilation, versions                                           |
| 3   | [ogg.md](ogg.md)                           | Pages, packets, sync and stream states, the skeleton stream                                |
| 4   | [demuxer.md](demuxer.md)                   | The Ogg demuxer, its plug-in interface, positions and seeking                              |
| 5   | [vorbis.md](vorbis.md)                     | Vorbis streams and files                                                                   |
| 6   | [opus.md](opus.md)                         | Opus streams                                                                               |
| 7   | [speex.md](speex.md)                       | Speex streams                                                                              |
| 8   | [theora.md](theora.md)                     | Theora streams                                                                             |
| 9   | [flac.md](flac.md)                         | Native FLAC streams                                                                        |
| 10  | [flac-ogg.md](flac-ogg.md)                 | FLAC in Ogg                                                                                |
| 11  | [tests.md](tests.md)                       | What the suite protects, and what it does not                                              |
| 12  | [findings.md](findings.md)                 | Defects, asymmetries, gaps, claims to verify                                               |

Part B, about the implementation language, is in
[language-notes/ocaml-c-interface.md](language-notes/ocaml-c-interface.md).

Documents considered and not written:

- **Error model.** One exception per C status, described in
  [binding-contract.md §5](binding-contract.md#5-errors) and in each §5.
- **Positions and seeking.** They exist only in the demuxer, which owns them.
- **Comments.** The framing differs per codec and the shared part is one table,
  [binding-contract.md §9.2](binding-contract.md#92-comments).

## Vocabulary

| Word             | Meaning                                                                                       |
| ---------------- | --------------------------------------------------------------------------------------------- |
| packet           | One codec unit, with a granule position and begin/end-of-stream flags                         |
| page             | One Ogg framing unit, a header and a body, carrying packets or parts of them                  |
| logical stream   | The pages that share a serial number, between a first page flagged BOS and a last flagged EOS |
| physical stream  | The bytes: logical streams multiplexed together, or chained one after the other               |
| granule position | A codec-defined 64-bit position. -1 on a packet means "not known"                             |
| sample           | One value per channel at one instant. Lengths count samples, never values                     |
| frame            | A codec's fixed run of samples (Opus, Speex, FLAC), or one picture (Theora)                   |

## How it was checked

Statements are from reading the code. Findings marked **checked** were run on
macOS arm64 with OCaml 5.5.2, libogg 1.3.6, libvorbis 1.3.7, libopus 1.6.1,
libspeex 1.2.1, libtheora 1.2.0 and libFLAC 1.5.0. Nothing was run on Linux or
Windows, on a big-endian machine, on OCaml 4, under a sanitizer, or from
several domains.
