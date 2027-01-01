# Theora

Sections as in [binding-contract.md](binding-contract.md).

## 1. Scope

An encoder and a decoder over Ogg stream states.

## 2. Objects

- `Encoder.t`: a libtheora encoder, its info and comments, and the granule
  position and packet number of its last packet.
- `Decoder.decoder` and `Decoder.t`: the same object before and after its headers
  are read. It holds libtheora's info, comments, setup and decoder, and the
  first video packet.

## 3. Types and constants

- `info` mirrors libtheora's. Encoded frame sizes are multiples of 16; the
  picture is a rectangle inside the frame.
- `yuv_buffer`: three planes, each with its width, height, stride and data.
- `default_granule_shift` stands for libtheora's default key frame granule shift,
  6 (finding D2).
- `version_string` is libtheora's; `version_number` its bitstream version as
  three integers.

## 4. Operations

```ocaml
exception Internal_error
exception Invalid_data
exception Unknown_error of int
exception Duplicate_frame
exception Done
exception Not_initialized
exception Bad_packet
exception Header_not_theora
exception Bad_header
exception Not_implemented
val version_string : string
val version_number : int * int * int
val is_keyframe : Ogg.Stream.packet -> bool
type colorspace =
    CS_unspecified
  | CS_ITU_REC_470M
  | CS_ITU_REC_470BG
  | CS_NSPACES
type pixelformat = PF_420 | PF_reserved | PF_422 | PF_444
type info = {
  frame_width : int;
  frame_height : int;
  picture_width : int;
  picture_height : int;
  picture_x : int;
  picture_y : int;
  colorspace : colorspace;
  pixel_fmt : pixelformat;
  target_bitrate : int;
  quality : int;
  keyframe_granule_shift : int;
  version_major : int;
  version_minor : int;
  version_subminor : int;
  fps_numerator : int;
  fps_denominator : int;
  aspect_numerator : int;
  aspect_denominator : int;
}
val default_granule_shift : int
type data_buffer =
    (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t
type yuv_buffer = {
  y_width : int;
  y_height : int;
  y_stride : int;
  y : data_buffer;
  u_width : int;
  u_height : int;
  u_stride : int;
  u : data_buffer;
  v_width : int;
  v_height : int;
  v_stride : int;
  v : data_buffer;
}
module Encoder :
  sig
    type t
    type settings = {
      keyframe_frequency : int option;
      vp3_compatible : bool option;
      soft_target : bool option;
      buffer_delay : int option;
      speed : int option;
    }
    val create : info -> settings -> (string * string) list -> t
    val encode_header : t -> Ogg.Stream.stream -> unit
    val encode_page :
      t -> Ogg.Stream.stream -> (unit -> yuv_buffer) -> Ogg.Page.t
    val encode_buffer :
      ?last:bool -> t -> Ogg.Stream.stream -> yuv_buffer -> unit
    val encode_packets :
      ?last:bool -> t -> yuv_buffer -> Ogg.Stream.packet list
    val frames_of_granulepos : t -> Int64.t -> Int64.t
    val eos : t -> Ogg.Stream.stream -> unit
  end
module Decoder :
  sig
    type decoder
    type t
    val check : Ogg.Stream.packet -> bool
    val create : unit -> decoder
    val headerin :
      decoder ->
      Ogg.Stream.packet -> t * info * string * (string * string) list
    val get_yuv : t -> Ogg.Stream.stream -> yuv_buffer
    val frames_of_granulepos : t -> Int64.t -> Int64.t
  end
module Skeleton :
  sig
    val fisbone :
      ?start_granule:Int64.t ->
      ?headers:(string * string) list ->
      serialno:Nativeint.t -> info:info -> unit -> Ogg.Stream.packet
  end
```

**Encoder**

- `create info settings comments` raises `Invalid_data` when libtheora refuses
  the configuration. `ENCODER` comes before the comments given. A
  `target_bitrate` of 0 selects constant `quality`, 0 to 63.
- Settings left to `None` are libtheora's. `keyframe_frequency` is the most
  frames between key frames, `buffer_delay` the rate buffer in frames, `speed`
  the speed level. `soft_target = Some true` replaces the rate flags by
  "cap underflow" only; `Some false` changes nothing.
- The first key frame interval libtheora accepts is two to the power of the
  granule shift.
- `encode_header` puts the three header packets in the stream.
- `encode_buffer ?last enc os frame` encodes a picture and submits its packets;
  `last` flags the final one EOS. `End_of_file` on a finished stream.
  `encode_packets` returns them instead. Duplicates are packets of no byte.
- `encode_page` calls a function for pictures until libogg gives a page.
- A plane shorter than its stride times its height raises `Invalid_data`.
- `frames_of_granulepos` is libtheora's frame index, from 0.
- `eos` is deprecated, as Speex's.

**Decoder**

- `check` is true when libtheora accepts the packet as a header.
- `headerin dec packet` is called with each packet from the first. It raises
  `Ogg.Not_enough_data` after each header, asking for the next packet, and
  `Invalid_data` on any refusal. The first video packet completes it: it returns
  the ready decoder, the info, the vendor and the comments, and keeps that packet
  (findings D2 and D18).
- `get_yuv dec os` decodes one packet, starting with the kept one, and returns a
  fresh copy of the whole frame, not the picture alone. `Duplicate_frame` says
  the previous frame is to be shown again.

`is_keyframe` tells a key frame's packet, and raises `Invalid_data` on a header.

## 5. Errors

| Exception                                           | C status                                                        |
| --------------------------------------------------- | --------------------------------------------------------------- |
| `Internal_error`, `Invalid_data`, `Not_implemented` | `TH_EFAULT`, `TH_EINVAL`, `TH_EIMPL`                            |
| `Bitstream_version_too_high`                        | `TH_EVERSION`; not in the interface, so callers cannot match it |
| `Bad_packet`, `Header_not_theora`, `Bad_header`     | `TH_EBADPACKET`, `TH_ENOTFORMAT`, `TH_EBADHEADER`               |
| `Duplicate_frame`                                   | `TH_DUPFRAME`                                                   |
| `Unknown_error n`                                   | any other; -1 is a picture whose size changed                   |

`Done` and `Not_initialized` are never raised.

## 6. Blocking and concurrency

The lock is released around the encoding of a picture and the output of a decoded
one. It is held while libtheora decodes a packet and while it packs one.

## 7. Callbacks

Only `encode_page`'s, called from OCaml.

## 8. Data transfer

Planes are read in place during an encoding call, and copied row padding included
when decoding.

## 9. Formats on the wire

All written by libtheora. The granule position is the last key frame's number,
shifted left by the granule shift, plus the number of frames since.

## 10. Demuxer plug-in

Name `theora`, a video track. The size reported is the frame's, not the
picture's. `Duplicate_frame` gives the last picture again, or `Internal_error`
when there is none. `restart` only changes the stream state: decoding goes on from
wherever it lands, a key frame or not.
