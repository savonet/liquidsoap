# Binding contract

What every library here obeys. Codec documents use these sections under the same
numbers, and answer "nothing" when one does not apply.

1. Scope
2. Objects
3. Types and constants
4. Operations
5. Errors
6. Blocking and concurrency
7. Callbacks
8. Data transfer
9. Formats on the wire
10. Ogg mapping

## 1. Scope

    ogg  <- vorbis, opus, flac.ogg
    flac <- flac.ogg

`flac` MUST build and work without `ogg`. No library installs a C header: what
crosses between packages is OCaml values.

Nothing is global. A library MUST NOT keep a registry, a setting or a buffer
that two objects share, other than the source of serial numbers
([ogg.md §5](ogg.md#5-serial-numbers)).

## 2. Objects

- An encoder, a decoder, a writer and a reader each have `close`. It frees the C
  memory at once. It MUST be idempotent and MUST NOT write, read or raise, except `Busy`
  while a call runs on the same object ([§6](#6-blocking-and-concurrency)).
- An object that is not closed MUST be freed once unreachable, also when its
  callbacks lead back to it.
- C memory MUST be declared to the collector at its real order of magnitude, so
  that abandoned objects do not pile up.
- Memory is freed on every failure path, construction included.
- The bindings never close what the caller opened.

An object is in one of these states:

| State    | Entered by                                                 | Allowed                                        |
| -------- | ---------------------------------------------------------- | ---------------------------------------------- |
| usable   | creation                                                   | everything                                     |
| finished | `finish`, for what encodes                                 | `close`; `finish` again, which returns nothing |
| failed   | an error that leaves the C state unknown ([§5](#5-errors)) | `close`; anything else raises `Failed`         |
| closed   | `close`                                                    | `close`; anything else raises `Closed`         |

Encoding with a finished object raises `Invalid_argument`. A reader whose seek was
interrupted is the one failed object that can recover
([reader.md §7](reader.md#7-duration-and-seeking)).

## 3. Types and constants

- Samples are `float array array`: one array per channel, all of one length.
- Positions and lengths inside a stream are 64-bit or OCaml `int`, never a C
  `int`. Times are floats, in seconds.
- Comments are a list of pairs, a key and a value, in order. A key MAY appear
  several times.
- Rates, channel counts and sizes are `int`, and are checked before being cut to a C
  type.

## 4. Operations

- **Encoders take samples, at any cut, and return bytes.** How the caller splits
  its input MUST NOT change the audio decoded. Input that does not fill a codec's
  unit is kept for the next call.
- **No samples means nothing.** Encoding a length of 0 MUST be accepted and do
  nothing. It never means the end.
- **One way to end**: `finish`. It encodes what is kept, and the codec's own delay,
  and returns the last bytes. What is decoded afterwards has exactly the length of
  the input.
- **No data, no stream.** An encoder that got no sample returns no byte, at
  `finish` too.
- **Decoders are pulled.** `read` returns one event: audio, something the caller
  should know, or the end. The end of the data is an event, never an exception.
- **Each call returns all that is due.** Output MUST NOT wait for a later call to be
  handed over.

## 5. Errors

Every package has these exceptions, or reuses `ogg`'s:

| Exception                         | Meaning                                                                      | Object after  |
| --------------------------------- | ---------------------------------------------------------------------------- | ------------- |
| `Invalid_argument`                | the caller broke a stated rule: channel count, lengths, a finished object    | unchanged     |
| `Invalid_configuration of string` | a configuration out of range or refused by the C library, with the reason    | never created |
| `Invalid_comment of string`       | a comment that cannot be written, with its key                               | unchanged     |
| `Busy`                            | used while another call on it is running ([§6](#6-blocking-and-concurrency)) | unchanged     |
| `Closed`, `Failed`                | [§2](#2-objects)                                                             | unchanged     |
| `Library_error of string`         | the C library reported a failure that is none of the above, with its text    | failed        |
| `Out_of_memory`                   | any allocation that failed                                                   | failed        |

- **Every argument is checked** before the C library sees it: channel count, equal
  lengths, offset and length within the arrays. A mistake of the caller raises; it
  MUST NOT read or write out of bounds.
- **A refused configuration is known at creation**, before any byte is produced.
- **Content is hostile.** Bytes read MUST NOT crash the process, stop it on an
  assertion, read or write out of bounds, allocate by a length that was not checked
  against the bytes present, or loop without end.
- **Damage is not an error.** Content that cannot be decoded is reported as an
  event, and reading goes on with what follows.
- The exceptions MUST have a registered printer that gives their text.

## 6. Blocking and concurrency

- Different objects MUST be usable at the same time from different domains.
- One object MAY be used from any thread or domain, one call at a time. A second call
  while one runs, from elsewhere or from inside a callback, MUST raise `Busy`.
- The runtime lock MUST be released around codec work. A C call that holds it stops
  every other domain at its next collection.
- While it is released, C code MUST NOT touch the OCaml heap, if only to read.
- An OCaml value that C holds while OCaml code can run or allocate MUST be known to the
  collector, and MUST be read again afterwards: a collection can have moved it.
- Every way out of a callback MUST leave the lock as it was on entry, failures included.
- All callbacks run on the calling thread. The bindings MUST NOT ask a C library to
  use threads of its own.

## 7. Callbacks

The only callbacks are a decoder's input:

```ocaml
type input = {
  read : bytes -> int -> int -> int;
  seekable : seekable option;
}
and seekable = {
  seek : int -> unit;  (* absolute, in bytes *)
  length : unit -> int;  (* of the whole input, in bytes *)
}
```

- `read buffer offset length` is `Unix.read`'s: it MAY return less than asked, and 0
  means the end. It MAY block. A result under 0 or over `length` raises
  `Invalid_argument` and is not used.
- The input starts at byte 0 of `seek`'s addressing, and the decoder counts bytes
  itself. `length` is asked only when needed.
- **No OCaml code runs from inside a C library.** The input is read before the library is
  called, which is then given whole packets or frames. What a library hands over by
  callbacks, such as encoded bytes, samples, metadata or errors, is kept in C memory, and
  becomes OCaml values once the library has returned.
- **An exception of a callback reaches the caller unchanged.** It thus never crosses a C
  library's frames.
- After one from `read` or `length`, a [reader](reader.md) and a native FLAC decoder are
  still usable, and the next call reads again from where the input is. After one from
  `seek`, they are as [reader.md §7](reader.md#7-duration-and-seeking) says.
- After the input has returned 0, later calls give the end again without reading,
  until a seek.

## 8. Data transfer

- Samples are nominally in [-1, 1].
- **To an encoder**: values are clipped to [-1, 1], and NaN is 0, for every codec.
- **From a decoder**: values are what the codec gives, not clipped. A lossy codec can
  go beyond [-1, 1]. The caller can lower the volume or clip; a decoder that clips
  has lost the choice.
- Arrays given are read during the call only. Arrays returned are fresh.
- **Channel order** is the same everywhere, FLAC's. A codec whose own order differs is
  permuted both ways by its binding.

| Channels | Order                                                                              |
| -------- | ---------------------------------------------------------------------------------- |
| 1        | mono                                                                               |
| 2        | left, right                                                                        |
| 3        | left, right, center                                                                |
| 4        | front left, front right, back left, back right                                     |
| 5        | front left, front right, center, back left, back right                             |
| 6        | front left, front right, center, LFE, back left, back right                        |
| 7        | front left, front right, center, LFE, back center, side left, side right           |
| 8        | front left, front right, center, LFE, back left, back right, side left, side right |

## 9. Formats on the wire

### 9.1 Byte order

Fields written or read by the bindings are put together byte by byte, or with
operations of a stated byte order. The machine's byte order MUST NOT matter, at run
time or build time.

### 9.2 Comments

All codecs carry Vorbis comments: a vendor string, a count, then that many
`KEY=value` strings, each preceded by its length. Lengths and count are unsigned,
32-bit, little-endian. What surrounds them is each codec's.

**Writing**

- A key is one character or more, each from 0x20 to 0x7D but `=`. A value is valid
  UTF-8 without a NUL. Anything else raises `Invalid_comment` before anything is
  written.
- A list takes less than 16 MiB, counted as it is written. It is FLAC's limit for a block,
  and it leaves room under the largest packet a reader accepts
  ([ogg.md §3](ogg.md#3-pages-to-packets)). More raises `Invalid_comment` too.
- Each package offers a function that splits a list in the comments that can be
  written together, in order, and the keys of the others, so that a caller can drop
  these. One that does not fit does not keep a shorter one after it from being written.
- Keys, values and order are written as given. The bindings add no comment: an
  `ENCODER` entry is the caller's to give.
- The vendor string names the codec library and its version.

**Reading**

- An entry is split at its first `=`. Keys are returned as they are; they compare
  without regard to case, which is left to the caller. Values are returned as bytes,
  since not all files hold valid UTF-8.
- An entry without `=` is skipped.
- A length or a count that goes past the end ends the list there. What was read before
  is returned. Bad comments MUST NOT make a stream unreadable.
- Bytes after the list are ignored.

## 10. Ogg mapping

Each Ogg codec gives the writer an encoder ([writer.md §5](writer.md#5-encoder-interface))
and the reader a decoder ([reader.md §8](reader.md#8-decoder-interface)). §10 of its
document says how.
