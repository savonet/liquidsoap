# Vorbis

Sections as in [binding-contract.md](binding-contract.md).

## 1. Scope

An encoder and a decoder over Ogg stream states, and a reader of whole files
through libvorbisfile.

## 2. Objects

| Object           | Holds                                                                                                   |
| ---------------- | ------------------------------------------------------------------------------------------------------- |
| `Encoder.t`      | libvorbis's info, analysis and block states                                                             |
| `Decoder.t`      | info, comments, synthesis and block states                                                              |
| `File.Decoder.t` | a libvorbisfile state, the three callbacks kept as global roots until it is finalised, the current link |

## 3. Types and constants

`info` mirrors libvorbis's: version, channels, rate, and the upper, nominal,
lower bit rates and window, as libvorbis gives them.

`bitstream` is the index of a chained logical stream, from 0; -1 is the whole
physical stream.

## 4. Operations

```ocaml
exception False
exception Invalid_parameters
exception Invalid_channels
exception Invalid_argument
exception Could_not_open_file
exception Not_vorbis
exception Bad_header
exception Read_error
exception Not_audio
exception Internal_fault
exception Hole_in_data
exception Bad_link
exception Version_mismatch
exception Not_implemented
exception Unknown_error of int
exception Utf8_failure of string
val string_of_exc : exn -> string option
type bitstream = int
type info = {
  vorbis_version : int;
  audio_channels : int;
  audio_samplerate : int;
  bitrate_upper : int;
  bitrate_nominal : int;
  bitrate_lower : int;
  bitrate_window : int;
}
val tags : (string, string) Hashtbl.t -> unit -> (string * string) list
module Encoder :
  sig
    type t
    val create : int -> int -> int -> int -> int -> t
    val create_vbr : int -> int -> float -> t
    val reset : t -> unit
    val headerout :
      ?encoder:string ->
      t -> Ogg.Stream.stream -> (string * string) list -> unit
    val headerout_packetout :
      ?encoder:string ->
      t ->
      (string * string) list ->
      Ogg.Stream.packet * Ogg.Stream.packet * Ogg.Stream.packet
    val get_channels : t -> int
    val encode_buffer_float :
      t -> Ogg.Stream.stream -> float array array -> int -> int -> unit
    val encode_buffer_float_ba :
      t ->
      Ogg.Stream.stream ->
      (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t
      array -> int -> int -> unit
    val time_of_granulepos : t -> Int64.t -> Nativeint.t
    val end_of_stream : t -> Ogg.Stream.stream -> unit
  end
module Decoder :
  sig
    type t
    val init :
      Ogg.Stream.packet -> Ogg.Stream.packet -> Ogg.Stream.packet -> t
    val info : t -> info
    val comments : t -> string * (string * string) list
    val check_packet : Ogg.Stream.packet -> bool
    val decode_pcm :
      t -> Ogg.Stream.stream -> float array array -> int -> int -> int
    val decode_pcm_ba :
      t ->
      Ogg.Stream.stream ->
      (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t
      array -> int -> int -> int
    val restart : t -> unit
  end
module File :
  sig
    module Decoder :
      sig
        type t
        val create :
          (int -> string * int) ->
          (int -> Unix.seek_command -> int) -> (unit -> int) -> t
        val openfile : string -> t * Unix.file_descr
        val openfile_with_fd : Unix.file_descr -> t
        val decode_float : t -> float array array -> int -> int -> int
        val decode_float_alloc : t -> int -> float array array
        val decode_float_ba :
          t ->
          (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t
          array -> int -> int -> int
        val decode_float_alloc_ba :
          t ->
          int ->
          (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t
          array
        val decode :
          t ->
          ?big_endian:bool ->
          ?sample_size:int -> ?signed:bool -> bytes -> int -> int -> int
        val streams : t -> int
        val bitstream : t -> bitstream
        val comments : t -> bitstream -> string * (string * string) list
        val info : t -> bitstream -> info
        val bitrate : t -> bitstream -> int
        val samples : t -> bitstream -> int
        val duration : t -> bitstream -> float
        val serialnumber : t -> bitstream -> int
      end
  end
module Skeleton :
  sig
    val fisbone :
      ?start_granule:Int64.t ->
      ?headers:(string * string) list ->
      serialno:Nativeint.t -> samplerate:Int64.t -> unit -> Ogg.Stream.packet
  end
```

**Encoder**

- `create channels rate max nominal min` uses managed bit rate, in bits per
  second; libvorbis reads -1 as unset. `create_vbr channels rate quality` uses
  quality -0.1 to 1.
- `headerout_packetout` returns the identification, comment and setup packets.
  `headerout` puts them in the stream. The comments are those given, then
  `ENCODER`.
- `encode_buffer_float enc os data offset length` submits samples, then puts
  every packet libvorbis produced into `os`, with the granule positions and
  flags libvorbis set. Input is copied. The array must have exactly the
  encoder's channel count, else `Invalid_channels`.
- The big array form checks also that the first channel is long enough
  (`Failure`).
- A submission of length 0 tells libvorbis the input ended: the last packets
  come out, the last flagged EOS, with the exact final granule position.
  `end_of_stream` does that.
- `time_of_granulepos` is the granule position over the rate, in seconds, cut to
  an integer.
- `reset` clears the whole state, the configuration included (finding D10).

**Decoder**

- `check_packet` is true when libvorbis accepts the packet as an identification
  header.
- `init p1 p2 p3` reads the three header packets, in order.
- `decode_pcm dec os buffer offset length` fills up to `length` samples, pulling
  packets as needed, and returns the count. It returns less only when `os` has
  no packet left. With none decoded it raises `Ogg.Not_enough_data`.
  - The array must have exactly the stream's channel count (`Invalid_channels`),
    each long enough for what is decoded (`Invalid_argument`).
  - Undelivered samples stay in the decoder for the next call.
  - A packet error raises at once: samples already written by this call are not
    reported.
- `restart` drops the decoder's overlap state, to go on from another point.

**Files**

- `create read seek tell`: `read n` returns a string and the number of bytes in
  it. `seek` and `tell` return a position, or -1 when the input is not seekable.
  The result of `seek` and `tell` is cut to a C `int` (finding D14).
- `openfile` opens read-only and returns the descriptor. `openfile_with_fd`
  closes the descriptor when it fails.
- `decode_float dec buffer offset length` and the big array form return the
  count decoded, at most `length`, often less. The `alloc` forms return fresh
  buffers of that count. `decode` gives interleaved integers in bytes, `length`
  and the result being in bytes; by default 16-bit, signed, little-endian. All
  raise `End_of_file` at the end.
- The number of channels can change at a link boundary.
- `bitstream` is the link of the last decoded data. `streams` counts links.
  `comments`, `info`, `bitrate`, `samples`, `duration`, `serialnumber` take a
  link index. `bitrate`, `samples` and `duration` return libvorbis's negative
  status as if it were a value (finding A4).

## 5. Errors

| Exception                                                               | C status                                                                       |
| ----------------------------------------------------------------------- | ------------------------------------------------------------------------------ |
| `False`                                                                 | `OV_FALSE`                                                                     |
| `Hole_in_data`                                                          | `OV_HOLE`: data was lost; decoding can go on                                   |
| `Read_error`, `Internal_fault`, `Not_implemented`, `Invalid_argument`   | `OV_EREAD`, `OV_EFAULT`, `OV_EIMPL`, `OV_EINVAL`                               |
| `Not_vorbis`, `Bad_header`, `Version_mismatch`, `Not_audio`, `Bad_link` | `OV_ENOTVORBIS`, `OV_EBADHEADER`, `OV_EVERSION`, `OV_ENOTAUDIO`, `OV_EBADLINK` |
| `Unknown_error n`                                                       | any other, such as `OV_EBADPACKET` (-136); 666 for a missing link's comments   |
| `Invalid_channels`                                                      | the array's channel count                                                      |
| `Invalid_parameters`                                                    | a file decoding buffer too small                                               |

`Could_not_open_file` and `Utf8_failure` are never raised. `string_of_exc`
describes them all, and is registered as an exception printer.

## 6. Blocking and concurrency

The lock is released around each libvorbis decoding call, around the whole
analysis loop of an encoding call, which writes to the Ogg stream state
meanwhile, and around every libvorbisfile call.

## 7. Callbacks

`File.Decoder` only, during any of its calls.

## 8. Data transfer

[binding-contract.md §8](binding-contract.md#8-data-transfer).

## 9. Formats on the wire

All written by libvorbis. The granule position counts samples.

## 10. Demuxer plug-in

Name `vorbis`. The three headers are pulled one at a time and kept. Each step
decodes at most 1024 samples. `False` from libvorbis counts as
`Ogg.Not_enough_data`. `restart` keeps the decoder and calls its `restart`.
