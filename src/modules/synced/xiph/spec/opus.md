# Opus

Sections as in [binding-contract.md](binding-contract.md).

## 1. Scope

An encoder and a decoder over Ogg stream states, one or two channels, channel
mapping family 0.

## 2. Objects

- `Decoder.t`: the two header packets and a libopus decoder.
- `Encoder.t`: the two header packets, the Ogg stream state, the sample rate,
  and a state holding the libopus encoder, the pre-skip, the running granule
  position and packet number, and one **held packet** of at most 4000 bytes.

## 3. Types and constants

`recommended_frame_size` is 5760 samples: 120 ms at 48 kHz, the longest packet.
`version_string` is libopus's.

## 4. Operations

```ocaml
exception Buffer_too_small
exception Internal_error
exception Invalid_packet
exception Unimplemented
exception Invalid_state
exception Alloc_fail
val recommended_frame_size : int
val version_string : string
type max_bandwidth =
    [ `Full_band
    | `Medium_band
    | `Narrow_band
    | `Super_wide_band
    | `Wide_band ]
type bandwidth =
    [ `Auto
    | `Full_band
    | `Medium_band
    | `Narrow_band
    | `Super_wide_band
    | `Wide_band ]
type generic_control =
    [ `Get_bandwidth of bandwidth ref
    | `Get_final_range of int ref
    | `Get_lsb_depth of int ref
    | `Get_pitch of int ref
    | `Reset_state
    | `Set_lsb_depth of int
    | `Set_phase_inversion_disabled of bool ]
module Decoder :
  sig
    type control =
        [ `Get_bandwidth of bandwidth ref
        | `Get_final_range of int ref
        | `Get_gain of int ref
        | `Get_lsb_depth of int ref
        | `Get_pitch of int ref
        | `Reset_state
        | `Set_gain of int
        | `Set_lsb_depth of int
        | `Set_phase_inversion_disabled of bool ]
    type t
    val check_packet : Ogg.Stream.packet -> bool
    val create :
      ?samplerate:int -> Ogg.Stream.packet -> Ogg.Stream.packet -> t
    val comments : t -> string * (string * string) list
    val channels : t -> int
    val apply_control : control -> t -> unit
    val decode_float :
      ?decode_fec:bool ->
      t -> Ogg.Stream.stream -> float array array -> int -> int -> int
    val decode_float_ba :
      ?decode_fec:bool ->
      t ->
      Ogg.Stream.stream ->
      (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t
      array -> int -> int -> int
  end
module Encoder :
  sig
    type application = [ `Audio | `Restricted_lowdelay | `Voip ]
    type signal = [ `Auto | `Music | `Voice ]
    type bitrate = [ `Auto | `Bitrate of int | `Bitrate_max ]
    type control =
        [ `Get_application of application
        | `Get_bandwidth of bandwidth ref
        | `Get_bitrate of bitrate ref
        | `Get_complexity of int ref
        | `Get_dtx of bool ref
        | `Get_final_range of int ref
        | `Get_force_channels of bool ref
        | `Get_inband_fec of bool ref
        | `Get_lookhead of int
        | `Get_lsb_depth of int ref
        | `Get_max_bandwidth of max_bandwidth
        | `Get_packet_loss_perc of int ref
        | `Get_pitch of int ref
        | `Get_samplerate of int
        | `Get_signal of signal ref
        | `Get_vbr of bool ref
        | `Get_vbr_constraint of bool ref
        | `Reset_state
        | `Set_application of application
        | `Set_bandwidth of bandwidth
        | `Set_bitrate of bitrate
        | `Set_complexity of int
        | `Set_dtx of bool
        | `Set_force_channels of bool
        | `Set_inband_fec of bool
        | `Set_lsb_depth of int
        | `Set_max_bandwidth of max_bandwidth
        | `Set_packet_loss_perc of int
        | `Set_phase_inversion_disabled of bool
        | `Set_signal of signal
        | `Set_vbr of bool
        | `Set_vbr_constraint of bool ]
    type t
    val create :
      ?pre_skip:int ->
      ?comments:(string * string) list ->
      ?gain:int ->
      samplerate:int ->
      channels:int -> application:application -> Ogg.Stream.stream -> t
    val header : t -> Ogg.Stream.packet
    val comments : t -> Ogg.Stream.packet
    val apply_control : control -> t -> unit
    val encode_float :
      ?frame_size:float -> t -> float array array -> int -> int -> int
    val encode_float_ba :
      ?frame_size:float ->
      t ->
      (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t
      array -> int -> int -> int
    val pre_skip : t -> int
    val eos : granulepos:Int64.t -> t -> unit
  end
```

**Encoder**

- `create` takes a sample rate of 8000, 12000, 16000, 24000 or 48000. Its
  `pre_skip` is in 48 kHz samples; the default is the encoder's lookahead scaled
  to 48 kHz (312 in the configuration run). A negative one also means the
  default. `gain` goes into the header only.
- `header` and `comments` give the two first packets. The caller puts them in the
  stream, each on its own page.
- `encode_float ?frame_size enc buffer offset length`: `frame_size` is in
  milliseconds, 20 by default, converted to samples by truncation. The longest
  whole number of frames that fits in `length` is encoded, one packet each, and
  the number of samples used is returned; the caller keeps the rest. Less than
  one frame raises `Buffer_too_small`.
- Each new packet advances the granule position by its length at 48 kHz, starting
  from 0. The pre-skip is not added. Packet numbers start at 2.
- A packet is submitted when the next is encoded, so the last can carry the EOS
  flag. `eos ~granulepos` submits the held packet with the flag and the position
  given, which lets the caller cut padding from the end. With none held it
  raises `Invalid_argument`. Without `eos` the last packet is never written.
- A packet of one byte, from discontinuous transmission, is submitted as any
  other, so that positions follow time.

**Decoder**

- `check_packet`: 8 bytes or more starting with `OpusHead`.
- `create ?samplerate p1 p2` raises `Invalid_packet` when `p1` is not a header,
  and `Invalid_argument` when it is shorter than 11 bytes or its version is not
  1. The rate is the output's, 48000 by default, whatever the header says.
- `comments` decodes the second packet on each call; `Invalid_packet` when it is
  malformed.
- `decode_float ?decode_fec dec os buffer offset length` decodes whole packets
  while what it has decoded is less than what remains of `length`, so it can
  stop at half of it (finding D16). Each packet must have as many channels as
  the buffer (finding D8). With no packet at all it raises
  `Ogg.Not_enough_data`.
- The header's pre-skip and gain are not applied, and a last page's shorter
  granule position does not cut the output (finding G5).

**Controls** map one to one to libopus's. `Set_…` takes a value, `Get_…` a
reference that receives it. `Reset_state` takes nothing and leaves the granule
position and the held packet alone. Three findings qualify them: D9, D15, A6.

## 5. Errors

| Exception                      | C status                |
| ------------------------------ | ----------------------- |
| `Invalid_argument "opus"`      | `OPUS_BAD_ARG`          |
| `Buffer_too_small`             | `OPUS_BUFFER_TOO_SMALL` |
| `Internal_error`               | `OPUS_INTERNAL_ERROR`   |
| `Invalid_packet`               | `OPUS_INVALID_PACKET`   |
| `Unimplemented`                | `OPUS_UNIMPLEMENTED`    |
| `Invalid_state`                | `OPUS_INVALID_STATE`    |
| `Alloc_fail`                   | `OPUS_ALLOC_FAIL`       |
| `Failure "Unknown opus error"` | any other               |

## 6. Blocking and concurrency

The lock is released around each packet's encoding or decoding.

## 7. Callbacks

Nothing.

## 8. Data transfer

[binding-contract.md §8](binding-contract.md#8-data-transfer).

## 9. Formats on the wire

`OpusHead`, 19 bytes, flagged BOS:

| Offset | Size | Field                                          |
| ------ | ---- | ---------------------------------------------- |
| 0      | 8    | `OpusHead`                                     |
| 8      | 1    | version, 1                                     |
| 9      | 1    | channels                                       |
| 10     | 2    | pre-skip, unsigned, 48 kHz samples             |
| 12     | 4    | sample rate given to `create`, for information |
| 16     | 2    | output gain, signed, 1/256 dB                  |
| 18     | 1    | channel mapping family, 0                      |

The second packet is `OpusTags` and the comments of
[binding-contract.md §9.2](binding-contract.md#92-comments), with nothing after
them.

Older writers of these bindings left files that differ in three ways: a pre-skip
of 3840 by default; packets of one byte dropped without advancing the granule
position, so that silence is missing from the timeline; and, before the held
packet, a stream ended by the empty page of [ogg.md §4](ogg.md#4-stream-packets-and-pages) instead of an EOS
flag on the last packet.

## 10. Demuxer plug-in

Name `opus`. The output rate is the module's `decoder_samplerate`, 48000, which
its interface does not expose. Each step asks for 5760 samples. `restart` makes a
new decoder from the kept headers.
