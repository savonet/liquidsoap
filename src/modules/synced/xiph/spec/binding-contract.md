# Binding contract

What the libraries share. Each codec document uses these sections under the
same numbers, so "§6" is the same topic everywhere. A codec document answers
with "nothing" when a section does not apply.

1. Scope
2. Objects
3. Types and constants
4. Operations
5. Errors
6. Blocking and concurrency
7. Callbacks
8. Data transfer
9. Formats on the wire
10. Demuxer plug-in

## 1. Scope

    ogg  <-  vorbis, opus, speex, theora, flac.ogg
    ogg  <-  ogg.decoder  <-  <codec>.decoder
    flac <-  flac.ogg  <-  flac.decoder

`flac` does not depend on `ogg`. A codec reaches libogg states that belong to
the `ogg` library through three accessors and three functions exported by its
installed C header: the sync state, the stream state and the packet of a value,
and conversions page to value, value to page, packet to value.

An encoder takes an Ogg stream state and submits packets to it. It never writes
pages, except Speex's page functions and Theora's `encode_page`, which return
them, and Ogg FLAC, where libFLAC writes the pages itself. The caller pulls
pages from the stream state, orders header pages across logical streams, and
ends the stream.

## 2. Objects

- A C state is owned by one OCaml value and freed by that value's finaliser.
  There is no explicit close anywhere.
- Each state is a heap block reached through one pointer. Every state counts
  for a fixed, small amount towards the garbage collector's pace; packets count
  for their size.
- Packets are copied out of libogg when they become OCaml values, and are
  immutable.
- Files opened by a convenience function return their descriptor, which the
  caller closes. The finaliser closes nothing.

## 3. Types and constants

- Sample rates, channel counts and sizes are OCaml integers, truncated to a C
  `int`.
- Granule positions are `int64`. Serial numbers are `nativeint`.
- Two audio buffer shapes exist: an array of float arrays, one per channel, and
  an array of one-dimensional `float32` big arrays, one per channel.
- A function over a buffer takes `buffer offset length`, in samples.

## 4. Operations

Operations on an Ogg stream state come in pairs of a submitting side (packets
in, pages out) and a reading side (pages in, packets out). A codec decoder
pulls packets itself from the stream state it is given and asks for more by
raising `Ogg.Not_enough_data`; the caller adds a page and calls again.

Packets pulled before a failure are consumed.

## 5. Errors

- Each C status has its own exception, registered by name when the library's
  module is initialised. A status with no exception of its own becomes the
  library's catch-all.
- Errors of the Ogg layer met inside a codec are `Ogg` exceptions.
- Failed allocations raise `Out_of_memory` where they are checked. Several are
  not.
- Invalid arguments are caught where a document says so. Elsewhere the C code
  trusts them (finding G1).

## 6. Blocking and concurrency

- The runtime lock is released around codec work and around every call that may
  invoke a callback. It is held while converting data.
- No state has a lock of its own. Two threads on the same state, or on a codec
  state and the Ogg stream state passed to it, race.
- Nothing prevents two domains from using different states at once, but Opus
  has one shared buffer (finding D17).

## 7. Callbacks

- A callback runs with the runtime lock held, on the thread that called the
  library, except FLAC's, which can also run on a thread created by libFLAC.
- An exception raised by a callback leaves through the C library's frames
  without unwinding them (finding G3). Speex's `feed` functions are the
  exception: they catch it, free their buffers and raise it again.
- A read callback returns the number of bytes placed in the buffer, 0 meaning
  end of data. The value is not checked against the buffer (finding D12).

## 8. Data transfer

Floating-point samples are nominally in [-1, 1].

| Library | To C, float arrays     | To C, big arrays | From C, float arrays   | From C, big arrays                            |
| ------- | ---------------------- | ---------------- | ---------------------- | --------------------------------------------- |
| Vorbis  | as is                  | as is            | clipped                | clipped, except `File.decode_float_ba`: as is |
| Opus    | clipped, NaN becomes 0 | as is            | clipped, NaN becomes 0 | as is                                         |
| Speex   | as is, 16-bit scale    | none             | as is, 16-bit scale    | none                                          |
| FLAC    | clipped, then scaled   | none             | scaled                 | none                                          |

Theora planes are unsigned bytes in big arrays, copied both ways or read in
place by the encoder during the call.

## 9. Formats on the wire

### 9.1 Byte order

Multi-byte fields written by the bindings are little-endian. Speex and Vorbis
headers are written by their C library.

### 9.2 Comments

All codecs carry Vorbis comments: a vendor string, a count, then that many
`KEY=value` strings, each preceded by its length, lengths and count being 32-bit
little-endian.

| Codec  | Around it                                | Written by | Vendor written                                             | Added entry                             | Key read    | Entry without `=` reads as |
| ------ | ---------------------------------------- | ---------- | ---------------------------------------------------------- | --------------------------------------- | ----------- | -------------------------- |
| Vorbis | `\x03vorbis` before, a framing bit after | libvorbis  | libvorbis's                                                | `ENCODER`, last, settable by `?encoder` | upper-cased | `(entry, "")`              |
| Opus   | `OpusTags` before                        | bindings   | `ocaml-opus by the Savonet Team.`                          | none                                    | as is       | raises `Not_found`         |
| Speex  | nothing                                  | bindings   | `ocaml-speex by the savonet team (http://savonet.sf.net/)` | none                                    | as is       | `("unkown_key_N", entry)`  |
| Theora | `\x81theora` before                      | libtheora  | libtheora's                                                | `ENCODER`, first, not settable          | as is       | `("", entry)`              |
| FLAC   | a VORBIS_COMMENT metadata block          | libFLAC    | libFLAC's                                                  | none                                    | upper-cased | `(entry, "")`              |

The added values are `ocaml-vorbis by the savonet team (http://savonet.sf.net/)`
and `ocaml-theora by the savonet team (http://savonet.sf.net/)`. Speex's `N`
counts entries without `=` from 1 within one call.

An entry is split at its first `=`. Only FLAC checks keys and values when
writing. Strings pass through NUL-terminated C strings, and are cut at a NUL,
except in Opus both ways and in Speex and Theora when reading.

## 10. Demuxer plug-in

Each `<codec>.decoder` library exposes `register : unit -> unit`, which adds
one entry to the demuxer's registry under the codec's name. Nothing registers
by itself on linking. The interface is
[demuxer.md §7](demuxer.md#7-plug-in-interface).
