# Opus

Sections as in [binding-contract.md](binding-contract.md).

## 1. Scope

Opus in Ogg (RFC 7845), both ways, one or two channels: channel mapping family 0. A
stream of another family is not playable.

## 2. Objects

Each link has a libopus state of its own, in both directions.

## 3. Types and constants

```ocaml
type config = {
  channels : int;
  sample_rate : int;
  application : [ `Voip | `Audio | `Restricted_lowdelay ];
  bitrate : [ `Auto | `Max | `Bits_per_second of int ];
  vbr : [ `None | `Constrained | `Unconstrained ];
  frame_duration : [ `Ms_2_5 | `Ms_5 | `Ms_10 | `Ms_20 | `Ms_40 | `Ms_60 ];
  complexity : int option;
  max_bandwidth : [ `Narrow | `Medium | `Wide | `Super_wide | `Full ] option;
  signal : [ `Voice | `Music ] option;
  dtx : bool;
  phase_inversion : bool;
}
val default : channels:int -> sample_rate:int -> config
```

| Field                     | Range                            | Default            |
| ------------------------- | -------------------------------- | ------------------ |
| `channels`                | 1, 2                             |                    |
| `sample_rate`             | 8000, 12000, 16000, 24000, 48000 |                    |
| `application`             |                                  | `` `Audio ``       |
| `bitrate`                 | 500 to 512000                    | `` `Auto ``        |
| `vbr`                     |                                  | `` `Constrained `` |
| `frame_duration`          |                                  | `` `Ms_20 ``       |
| `complexity`              | 0 to 10                          | libopus's          |
| `max_bandwidth`, `signal` |                                  | libopus's          |
| `dtx`                     |                                  | false              |
| `phase_inversion`         |                                  | true               |

Settings are a record given once. There are no controls on a running encoder.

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

As the contract.

## 9. Formats on the wire

`OpusHead`, 19 bytes for family 0:

| Offset | Size | Field                                     | Written             |
| ------ | ---- | ----------------------------------------- | ------------------- |
| 0      | 8    | `OpusHead`                                |                     |
| 8      | 1    | version                                   | 1                   |
| 9      | 1    | channels                                  |                     |
| 10     | 2    | pre-skip, unsigned, in samples at 48 kHz  | the encoder's delay |
| 12     | 4    | sample rate of the input, for information | the configuration's |
| 16     | 2    | output gain, signed, in 1/256 dB          | 0                   |
| 18     | 1    | channel mapping family                    | 0                   |

The second packet is `OpusTags` and the comments, with nothing after. The vendor is
libopus's version string.

**Reading the header.** A version up to 15 is accepted, and 16 or more refused. Refused
too: fewer than 19 bytes, a family other than 0, a channel count other than 1 or 2. More
than 19 bytes is accepted. A second packet that does not start with `OpusTags` is damage
in headers.

## 10. Ogg mapping

Name `opus`. Granule positions count samples at 48 kHz, whatever the input's rate.

**Encoding**

- Samples are kept until a frame is whole. Each frame is a packet, whose position is the
  end of the frame at 48 kHz, counted from 0.
- The pre-skip is the lookahead libopus reports for this configuration, at 48 kHz.
- A packet of one or two bytes, from discontinuous transmission, is written as any
  other. Leaving it out would take its time out of the stream.
- `finish` adds silence until the frames cover the input and the pre-skip, with as few
  frames as that takes. The last packet is flagged EOS, and its position is the pre-skip
  plus the input's length, both at 48 kHz. As the lookahead is never 0, `finish` always
  has a packet to flag.

**Decoding**

- Recognised by 8 bytes or more that start with `OpusHead`.
- **Output is at 48000 Hz**, and `sample_rate` says so. The header's rate is information
  only. One rate keeps positions and samples the same thing.
- Output has the header's channel count. A packet may be coded with another one:
  libopus converts.
- A packet's duration is in its first bytes. It is at most 120 ms, and a packet that
  says more, or is empty, is malformed.
- The pre-skip is the header's, applied by the reader.
- **The output gain is applied**: samples are multiplied by 10^(gain / 5120). The gains
  of `R128_…` comments are left to the caller, which sees them.
- The pre-roll is 3840 samples, 80 ms, as RFC 7845 recommends.
- On a first page whose position is lower than its duration, and which is not EOS,
  nothing is dropped. RFC 7845 calls such a stream invalid; refusing it would lose all
  its audio for one wrong number.
