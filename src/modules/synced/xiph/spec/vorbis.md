# Vorbis

Sections as in [binding-contract.md](binding-contract.md).

## 1. Scope

Vorbis in Ogg, both ways, over libvorbis and libvorbisenc. libvorbisfile is not used:
[reader.md](reader.md) does its work for every codec.

## 2. Objects

Each link has libvorbis states of its own, in both directions.

## 3. Types and constants

```ocaml
type bitrate =
  | Quality of float
  | Managed of { nominal : int option; minimum : int option; maximum : int option }
type config = { channels : int; sample_rate : int; bitrate : bitrate }
```

- `channels` is 1 to 8: beyond, Vorbis gives no meaning to a channel.
- `Quality` is -0.1 to 1. Rates are in bits per second, over 0. At least one is given,
  and `minimum <= nominal <= maximum` holds for those given. A constant rate is three
  equal ones.
- What libvorbisenc refuses beyond that is `Invalid_configuration` too, as the bit rates
  it can reach depend on the sample rate and the channels.

## 4. Operations

```ocaml
val encoder : ?page_size:int -> ?page_duration:float -> config -> Ogg.Writer.encoder
val decoder : Ogg.Reader.decoder
```

## 5. Errors

Nothing of its own.

## 6. Blocking and concurrency

As the contract.

## 7. Callbacks

Nothing.

## 8. Data transfer

libvorbis's channel order differs from the contract's for 3 channels and for 5 to 8:

| Channels | Vorbis order                                                                       |
| -------- | ---------------------------------------------------------------------------------- |
| 3        | left, center, right                                                                |
| 5        | front left, center, front right, back left, back right                             |
| 6        | as 5, then LFE                                                                     |
| 7        | front left, center, front right, side left, side right, back center, LFE           |
| 8        | front left, center, front right, side left, side right, back left, back right, LFE |

A stream of more than 8 channels is played in its own order.

## 9. Formats on the wire

Packets are libvorbis's. Three headers: `\x01vorbis` and the format, `\x03vorbis` and
the comments followed by a framing bit, `\x05vorbis` and the setup. The vendor is
libvorbis's.

## 10. Ogg mapping

Name `vorbis`. The granule position counts samples.

**Encoding.** libvorbis gives packets, positions and flags. `finish` tells it that the
input ended, and it gives the last packets with the exact length. In libvorbis, a
submission of no sample means the end, so one MUST NOT happen before.

**Decoding**

- Recognised by libvorbis's check of an identification header.
- A packet's duration is a quarter of the sum of its block size and the one before, and
  0 for the first. The rest of the overlap is never given.
- The comments are read by the binding, and libvorbis is given an empty list in their
  place, as it refuses a stream whose comments are damaged.
- Pre-skip is 0. Pre-roll is the larger block size.
- **Only the reader trims.** libvorbis also cuts samples when it is given a packet's
  granule position and end flag, so it MUST be given neither: position -1, and no end.
  Otherwise a packet gives fewer samples than its duration, and the cut is made twice.
- On a first page whose position is lower than its duration, and which is not EOS, the
  excess is dropped from the start: it is how a Vorbis stream is cut at its beginning.
- A header or a comment packet in the middle of the audio is refused, as damage.
