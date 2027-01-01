# Speex

Sections as in [binding-contract.md](binding-contract.md).

## 1. Scope

Headers, an encoder and a decoder over Ogg stream states, and a wrapper that
decodes a physical stream without the demuxer.

## 2. Objects

- `Encoder.t`: a libspeex encoder, its bit packer, the frames per packet, and
  the count of frames encoded.
- `Decoder.t`: a libspeex decoder, its bit reader, and a stereo state wired to
  the in-band stereo message.
- `Header.t`: a plain record mirroring libspeex's header.

## 3. Types and constants

| Mode             | Number | Frame, samples |
| ---------------- | ------ | -------------- |
| `Narrowband`     | 0      | 160            |
| `Wideband`       | 1      | 320            |
| `Ultra_wideband` | 2      | 640            |

`header_string_length` is 8, `header_version_length` 20.

Each `control` constructor stands for the libspeex request of the same name. All
take and give integers, where libspeex wants a `float` for the two VBR quality
requests (finding D13).

## 4. Operations

```ocaml
exception Invalid_frame_size
type mode = Narrowband | Wideband | Ultra_wideband
type control =
    SPEEX_RESET_STATE
  | SPEEX_SET_ENH
  | SPEEX_GET_ENH
  | SPEEX_GET_FRAME_SIZE
  | SPEEX_SET_QUALITY
  | SPEEX_SET_MODE
  | SPEEX_GET_MODE
  | SPEEX_SET_LOW_MODE
  | SPEEX_GET_LOW_MODE
  | SPEEX_SET_HIGH_MODE
  | SPEEX_GET_HIGH_MODE
  | SPEEX_SET_VBR
  | SPEEX_GET_VBR
  | SPEEX_SET_VBR_QUALITY
  | SPEEX_GET_VBR_QUALITY
  | SPEEX_SET_COMPLEXITY
  | SPEEX_GET_COMPLEXITY
  | SPEEX_SET_BITRATE
  | SPEEX_GET_BITRATE
  | SPEEX_SET_SAMPLING_RATE
  | SPEEX_GET_SAMPLING_RATE
  | SPEEX_SET_VAD
  | SPEEX_GET_VAD
  | SPEEX_SET_ABR
  | SPEEX_GET_ABR
  | SPEEX_SET_DTX
  | SPEEX_GET_DTX
  | SPEEX_SET_SUBMODE_ENCODING
  | SPEEX_GET_SUBMODE_ENCODING
  | SPEEX_SET_PLC_TUNING
  | SPEEX_GET_PLC_TUNING
  | SPEEX_SET_VBR_MAX_BITRATE
  | SPEEX_GET_VBR_MAX_BITRATE
  | SPEEX_SET_HIGHPASS
  | SPEEX_GET_HIGHPASS
  | SPEEX_GET_ACTIVITY
module Header :
  sig
    type t = {
      id : string;
      version : string;
      version_id : int;
      header_size : int;
      rate : int;
      mode : mode;
      mode_bitstream_version : int;
      nb_channels : int;
      bitrate : int;
      frame_size : int;
      vbr : bool;
      frames_per_packet : int;
      extra_headers : int;
    }
    val header_string_length : int
    val header_version_length : int
    val init :
      ?frames_per_packet:int ->
      ?mode:mode -> ?vbr:bool -> nb_channels:int -> rate:int -> unit -> t
    val encode_header_packetout :
      t -> (string * string) list -> Ogg.Stream.packet * Ogg.Stream.packet
    val encode_header :
      t -> (string * string) list -> Ogg.Stream.stream -> unit
    val header_of_packet : Ogg.Stream.packet -> t
    val comments_of_packet :
      Ogg.Stream.packet -> string * (string * string) list
  end
module Encoder :
  sig
    type t
    val init : mode -> int -> t
    val get : t -> control -> int
    val set : t -> control -> int -> unit
    val encode_page :
      t -> Ogg.Stream.stream -> (unit -> float array) -> Ogg.Page.t
    val encode_page_stereo :
      t -> Ogg.Stream.stream -> (unit -> float array array) -> Ogg.Page.t
    val encode_page_int :
      t -> Ogg.Stream.stream -> (unit -> int array) -> Ogg.Page.t
    val encode_page_int_stereo :
      t -> Ogg.Stream.stream -> (unit -> int array array) -> Ogg.Page.t
    val encode_packet_int :
      ?eos:bool ->
      granulepos:Int64.t -> t -> Ogg.Stream.stream -> int array array -> unit
    val eos : t -> Ogg.Stream.stream -> unit
  end
module Decoder :
  sig
    type t
    val init : mode -> t
    val get : t -> control -> int
    val set : t -> control -> int -> unit
    val decode : t -> Ogg.Stream.stream -> float array list
    val decode_stereo : t -> Ogg.Stream.stream -> float array array list
    val decode_feed : t -> Ogg.Stream.stream -> (float array -> unit) -> unit
    val decode_feed_stereo :
      t -> Ogg.Stream.stream -> (float array array -> unit) -> unit
    val decode_int : t -> Ogg.Stream.stream -> int array list
    val decode_int_stereo : t -> Ogg.Stream.stream -> int array array list
    val decode_int_feed :
      t -> Ogg.Stream.stream -> (int array -> unit) -> unit
    val decode_int_feed_stereo :
      t -> Ogg.Stream.stream -> (int array array -> unit) -> unit
  end
module Wrapper :
  sig
    module Decoder :
      sig
        exception Not_speex
        type t
        type read = bytes -> int -> int -> int
        val open_sync : Ogg.Sync.t -> t
        val open_file : string -> t * Unix.file_descr
        val open_feed : read -> t
        val serial : t -> nativeint
        val comments : t -> (string * string) list
        val header : t -> Header.t
        val decode : t -> float array list
        val decode_stereo : t -> float array array list
        val decode_feed : t -> (float array -> unit) -> unit
        val decode_feed_stereo : t -> (float array array -> unit) -> unit
        val decode_int : t -> int array list
        val decode_int_stereo : t -> int array array list
        val decode_int_feed : t -> (int array -> unit) -> unit
        val decode_int_feed_stereo : t -> (int array array -> unit) -> unit
      end
  end
module Skeleton :
  sig
    val fisbone :
      ?start_granule:Int64.t ->
      ?headers:(string * string) list ->
      serialno:nativeint -> header:Header.t -> unit -> Ogg.Stream.packet
  end
```

**Headers**

- `Header.init` fills a header with libspeex's defaults for the mode and rate,
  then sets channels, frames per packet (1) and VBR (true).
- `encode_header_packetout` gives the header packet, flagged BOS, and the comment
  packet. `encode_header` puts both in a stream.
- The header's VBR field is not taken from the record (finding D4).
- `header_of_packet` raises `Invalid_argument` when the packet is shorter than
  libspeex's header or libspeex refuses it. `comments_of_packet` raises
  `Failure` on malformed comments.

**Encoder**

- `init mode frames_per_packet`. `get` and `set` apply a control;
  `Invalid_argument` only when libspeex answers -2.
- `encode_packet_int ?eos ~granulepos enc os samples` encodes exactly one packet
  from one array per channel, one or two, each of `frames_per_packet` frames,
  else `Invalid_frame_size`. The granule position and EOS flag are the caller's.
  Packet numbers start at 2.
- `encode_page` and its three variants call a function for one frame at a time,
  encode, and submit a packet each `frames_per_packet` frames, until libogg gives
  a page, which they return. The granule position is the number of samples
  encoded. An exception of the function passes through, with what was encoded
  kept. They raise `Ogg.End_of_stream` on a finished stream.
- Two channels are coded as one, plus in-band stereo messages. Stereo input is
  interleaved.
- `eos` submits an empty packet flagged EOS. It is deprecated: the stream it
  makes is invalid, and `Ogg.Stream.terminate` replaces it.

**Decoder**

- Every function pulls all the packets available, and decodes each to its end.
  The `feed` forms call back per frame, and always end by raising
  `Ogg.Not_enough_data`. The list forms return the frames, and raise it only when
  there is none.
- Stereo forms split each frame into two arrays.
- Findings D1, D2 and D3 describe what the integer and stereo forms give.

**Wrapper**

- `open_sync` reads logical streams until one is Speex, prints on standard output
  when one is not, takes its comments from its next page, and sets the decoder's
  rate. `Not_speex` is raised when a first packet is missing; a page without BOS
  raises `Not_found`.
- The decoding functions read pages as needed, skip other streams' pages, and
  open the next chained stream by themselves. `serial`, `comments` and `header`
  then follow it. `Ogg.End_of_stream` at the end.

## 5. Errors

`Invalid_frame_size`, `Invalid_argument`, `Failure`, and `Ogg`'s. libspeex's
"unknown request" answer, -1, is ignored.

## 6. Blocking and concurrency

The lock is released around each frame's encoding or decoding.

## 7. Callbacks

The frame sources of `encode_page` and the consumers of the `feed` forms.
Exceptions pass safely.

## 8. Data transfer

Samples are at 16-bit scale, -32768 to 32767, in floats too. Integers are cut to
16 bits, not clipped.

## 9. Formats on the wire

The header is libspeex's structure, 80 bytes:

| Offset | Size | Field                         |
| ------ | ---- | ----------------------------- |
| 0      | 8    | `Speex` and three spaces      |
| 8      | 20   | libspeex version, zero-padded |
| 28     | 4    | version number, 1             |
| 32     | 4    | header size, 80               |
| 36     | 4    | rate                          |
| 40     | 4    | mode                          |
| 44     | 4    | mode bitstream version, 4     |
| 48     | 4    | channels                      |
| 52     | 4    | bit rate, -1                  |
| 56     | 4    | frame size                    |
| 60     | 4    | VBR, 0 or 1                   |
| 64     | 4    | frames per packet             |
| 68     | 4    | extra headers                 |
| 72     | 8    | reserved                      |

From a file these bindings wrote, 44100 Hz, wideband, one channel, five frames
per packet:

    53706565 78202020 312e322e 30000000
    00000000 00000000 00000000 01000000
    50000000 44ac0000 01000000 04000000
    01000000 ffffffff 40010000 04000000
    05000000 00000000 40010000 00000000

Its VBR field is 4 and its first reserved field 320, where the table says 0 or 1
and zero: finding D4.

Comments have no prefix and no framing bit. The granule position counts samples.

## 10. Demuxer plug-in

Name `speex`. A stream is Speex when its first packet decodes as a header. Two
packets are pulled: header and comments. Extra headers the header announces are
not skipped. Decoding uses the integer form, divided by 32768. A stream of other
than two channels is decoded as one. `restart` resets libspeex's state.
