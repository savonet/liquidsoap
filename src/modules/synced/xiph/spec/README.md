# OCaml Xiph bindings: specification

What the bindings MUST, SHOULD and MAY do. These words have the meaning of
RFC 2119. Everything needed to implement the bindings is in this directory, the
C libraries' public documentation, and RFC 3533, 5334, 7845 and 9639.

## Purpose

Turn audio samples into Vorbis, Opus and FLAC streams, and back. Ogg is handled
entirely here: a caller that writes gives samples and gets bytes; a caller that
reads gives bytes and gets samples, formats, comments and the places where a new
link starts. A caller never sees a page or a packet.

## Packages

| Package  | Library    | Holds                                                 | Over                    | Document                                                         |
| -------- | ---------- | ----------------------------------------------------- | ----------------------- | ---------------------------------------------------------------- |
| `ogg`    | `ogg`      | Framing, the writer, the reader, the codec interfaces | libogg                  | [ogg.md](ogg.md), [writer.md](writer.md), [reader.md](reader.md) |
| `vorbis` | `vorbis`   | Vorbis in Ogg                                         | libvorbis, libvorbisenc | [vorbis.md](vorbis.md)                                           |
| `opus`   | `opus`     | Opus in Ogg                                           | libopus                 | [opus.md](opus.md)                                               |
| `flac`   | `flac`     | Native FLAC, with no dependency on `ogg`              | libFLAC                 | [flac.md](flac.md)                                               |
| `flac`   | `flac.ogg` | FLAC in Ogg                                           | libFLAC                 | [flac-ogg.md](flac-ogg.md)                                       |

Out of scope: video, other Ogg codecs, opening files, choosing a decoder for a
file, and the applications.

## Reading order

Also the order in which to build, each with its checks before the next.

| #   | Document                                   | Owns                                                                                   |
| --- | ------------------------------------------ | -------------------------------------------------------------------------------------- |
| 1   | [binding-contract.md](binding-contract.md) | What all share: samples, comments, errors, locking, callbacks, release, section layout |
| 2   | [build.md](build.md)                       | Packages, detection, versions                                                          |
| 3   | [ogg.md](ogg.md)                           | Pages, packets, the pager, serial numbers                                              |
| 4   | [writer.md](writer.md)                     | Links, output, the encoder interface                                                   |
| 5   | [reader.md](reader.md)                     | Links, positions, trimming, damage, seeking, the decoder interface                     |
| 6   | [vorbis.md](vorbis.md)                     | Vorbis                                                                                 |
| 7   | [opus.md](opus.md)                         | Opus                                                                                   |
| 8   | [flac.md](flac.md)                         | Native FLAC                                                                            |
| 9   | [flac-ogg.md](flac-ogg.md)                 | FLAC in Ogg                                                                            |
| 10  | [tests.md](tests.md)                       | Conformance                                                                            |

[flac-known-complexity.md](flac-known-complexity.md) lists what went wrong before when binding
libFLAC, and the rule and the check that answer each. Read it before building `flac`.

[language-notes/ocaml-c-interface.md](language-notes/ocaml-c-interface.md) is
advice about OCaml's C interface. It requires nothing.

OCaml interfaces in these documents show shapes. Names MAY change; the
operations and what they promise are binding.

## Vocabulary

| Word             | Meaning                                                                                               |
| ---------------- | ----------------------------------------------------------------------------------------------------- |
| sample           | One value per channel at one instant. Lengths and positions count samples, never values               |
| packet           | One codec unit: bytes, a granule position, flags for the beginning and end of its stream              |
| page             | One Ogg framing unit, carrying packets or parts of them                                               |
| logical stream   | The pages that share a serial number, from a page flagged BOS to a page flagged EOS                   |
| link             | Logical streams that begin together. Their BOS pages come first, before any other page                |
| physical stream  | All the bytes: links, one after the other                                                             |
| granule position | A codec-defined 64-bit position on a page: that of the last packet ending there, or -1 when none does |
| gap              | A place where audio was lost                                                                          |
| caller           | The program that uses the bindings                                                                    |

## What the caller owns

The bindings do not decide any of this:

- sample rate conversion, mixing of channels, any time unit but samples and
  seconds;
- when a new link starts, and which comments it carries;
- what to do after a gap, a damaged link or an error;
- files, sockets, and everything about them but reading, seeking and length;
- MIME types, extensions, priorities between decoders, logging.
