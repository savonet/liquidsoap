# FLAC

Native FLAC streams. Sections as in [binding-contract.md](binding-contract.md). FLAC in
Ogg is [flac-ogg.md](flac-ogg.md).

## 1. Scope

An encoder that returns bytes and a decoder that reads an input. No dependency on `ogg`.

## 2. Objects

As the contract.

## 3. Types and constants

```ocaml
type config = {
  channels : int;
  sample_rate : int;
  bits_per_sample : int;
  compression : int;
}
type picture = { mime_type : string; data : string }
type info = {
  channels : int;
  sample_rate : int;
  bits_per_sample : int;
  total_samples : int64 option;
  vendor : string;
  comments : (string * string) list;
}
type event = Audio of float array array | Gap of int option | End
```

| Field             | Range                 | Default |
| ----------------- | --------------------- | ------- |
| `channels`        | 1 to 8                |         |
| `sample_rate`     | 1 to 655350           |         |
| `bits_per_sample` | 8, 12, 16, 20, 24, 32 | 16      |
| `compression`     | 0 to 8                | 5       |

Streams written are in FLAC's streamable subset, so that a frame can be decoded without
the header. What the subset excludes, such as some rates over 65535, is
`Invalid_configuration`.

## 4. Operations

```ocaml
module Encoder : sig
  type output = { data : string; rewrite : (int * string) option }
  val create : ?comments:(string * string) list -> ?picture:picture -> config -> t
  val encode : t -> float array array -> int -> int -> output
  val finish : t -> output
  val header : t -> string
  val close : t -> unit
end
module Decoder : sig
  exception Not_flac
  val create : input -> t
  val info : t -> info
  val read : t -> event
  val position : t -> float
  val duration : t -> float option
  val can_seek : t -> bool
  val seek : t -> float -> float
  val close : t -> unit
end
```

**Encoder**

- The first output starts with the header. `header` gives it from creation on.
- `data` holds whole frames. A late reader gets the header, then the output of any later
  call.
- `finish` returns the last frame, and a `rewrite`: the STREAMINFO block with the total
  of samples, the MD5 and the frame sizes, at its place in the stream. It is
  as many bytes as it replaces, at a position counted from the first byte returned. A
  caller whose destination can seek SHOULD apply it. Without it these stay unknown, and the stream is
  valid.
- The caller's destination is never read, written or moved by the encoder.
- Metadata cannot change in a stream, and streams cannot be put one after the other. A
  caller that needs it uses Ogg.

**Decoder**

- `create` reads up to the first frame. `Not_flac` when the input does not start with a
  FLAC stream whose STREAMINFO is valid. An ID3v2 tag before it is skipped. Missing
  comments are an empty vendor and an empty list. With several comment blocks, the first
  counts. Damage in any other block but STREAMINFO is ignored when its length allows to go
  on, and otherwise the next frame is looked for.
- `read` gives one frame. `End` when the input ends, in a frame or not.
- **Damage**: a lost synchronisation, a bad header or a bad checksum gives one `Gap`, and
  reading goes on at the next good frame. The audio of a bad frame is not given. The
  samples lost are the distance between the frames' positions.
- A frame whose channels, rate or depth differ from STREAMINFO's is damage.
  A frame cut short by the end of the input is not damage, and neither is what follows the
  last of the samples STREAMINFO announces. Damage with no good frame after it gives
  `Gap None`, then `End`.
- `position` is the time of the next sample `read` gives. Position 0 is the first sample of
  the first frame, whatever its number: a stream can be joined late.
- `duration` is STREAMINFO's total over the rate, `None` when unknown. It needs no
  seeking. A total of 0, or one that a seek shows to be wrong, is unknown.
- `seek t` is exact to the sample, and answers as
  [reader.md §7](reader.md#7-duration-and-seeking): limited to the duration when it is
  known. **Samples the C library gives during the seek are the next ones `read` returns.**
  When the stream ends before the sample, the decoder is at its end, and the position
  returned says so.
  `Not_seekable` when the input cannot.

## 5. Errors

`Not_flac`, `Not_seekable`.

## 6. Blocking and concurrency

As the contract.

## 7. Callbacks

The decoder's input, and nothing for the encoder.

## 8. Data transfer

With `n` bits per sample and `S` = 2^(n-1):

- **to C**: multiply by `S`, round to the nearest, limit to [-S, S - 1];
- **from C**: divide by `S`.

A FLAC stream decoded and encoded again at the same depth MUST give the same integers.
All depths from 4 to 32 are decoded this way.

## 9. Formats on the wire

`fLaC`, STREAMINFO, a comment block, always, then the picture, if any, as a front cover.
The vendor is libFLAC's.

## 10. Ogg mapping

None: native FLAC has its own framing.
