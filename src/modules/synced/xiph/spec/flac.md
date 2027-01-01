# FLAC

Native FLAC streams. Sections as in [binding-contract.md](binding-contract.md).
FLAC in Ogg is [flac-ogg.md](flac-ogg.md).

## 1. Scope

An encoder and a decoder driven by callbacks, file helpers, and conversions
from and to 16-bit PCM. No dependency on `ogg`.

## 2. Objects

- `Decoder.t`: a libFLAC decoder, its stream info and comments once read, and
  the caller's callbacks.
- The C side needs its callbacks as global roots. For the decoder they reach the
  caller's callbacks only while a call is running, so a decoder whose callbacks
  lead back to it can be collected. The encoder has no such indirection (finding
  A5).
- `Encoder.t`: a libFLAC encoder, its metadata blocks, and its parameters.
- Global roots are removed by a first finaliser, C memory by a second.

## 3. Types and constants

`Decoder.state` is libFLAC's. `Decoder.info` is STREAMINFO: rate, channels, bits
per sample, total samples (0 when unknown), and 16 bytes of MD5.

## 4. Operations

```ocaml
module Decoder :
  sig
    type t
    type info = {
      sample_rate : int;
      channels : int;
      bits_per_sample : int;
      total_samples : int64;
      md5sum : string;
    }
    type comments = string * (string * string) list
    type state =
        [ `Aborted
        | `End_of_stream
        | `Memory_allocation_error
        | `Ogg_error
        | `Read_frame
        | `Read_metadata
        | `Search_for_frame_sync
        | `Search_for_metadata
        | `Seek_error
        | `Uninitialized ]
    exception Lost_sync
    exception Bad_header
    exception Frame_crc_mismatch
    exception Unparseable_stream
    exception Not_flac
    val create :
      ?seek:(int64 -> unit) ->
      ?tell:(unit -> int64) ->
      ?length:(unit -> int64) ->
      ?eof:(unit -> bool) ->
      read:(bytes -> int -> int -> int) ->
      write:(float array array -> unit) -> unit -> t * info * comments option
    val process : t -> unit
    val seek : t -> Int64.t -> bool
    val flush : t -> bool
    val reset : t -> bool
    val state : t -> state
    val to_s16le : float array array -> string
    module File :
      sig
        type handle = {
          fd : Unix.file_descr;
          dec : t;
          info : info;
          comments : (string * (string * string) list) option;
        }
        val create_from_fd :
          write:(float array array -> unit) -> Unix.file_descr -> handle
        val create : write:(float array array -> unit) -> string -> handle
      end
  end
module Encoder :
  sig
    type t
    type params = {
      channels : int;
      bits_per_sample : int;
      sample_rate : int;
      compression_level : int option;
      total_samples : int64 option;
    }
    type comments = (string * string) list
    exception Invalid_data
    exception Invalid_metadata
    val vorbiscomment_entry_name_is_legal : string -> bool
    val vorbiscomment_entry_value_is_legal : string -> bool
    type picture = { mime_type : string; picture : string; }
    val create :
      ?comments:comments ->
      ?picture:picture ->
      ?seek:(int64 -> unit) ->
      ?tell:(unit -> int64) -> write:(bytes -> unit) -> params -> t
    val process : t -> float array array -> unit
    val finish : t -> unit
    val from_s16le : string -> int -> float array array
    module File :
      sig
        type handle = { fd : Unix.file_descr; enc : t; }
        val create_from_fd :
          ?comments:comments -> params -> Unix.file_descr -> handle
        val create : ?comments:comments -> params -> string -> handle
      end
  end
exception Internal
```

**Decoder**

- `create` reads all metadata before returning. `Not_flac` when the input ends
  without a STREAMINFO. Comments are `None` without a comment block.
- `seek`, `tell`, `length` and `eof` are optional; without them libFLAC is told
  they are unsupported, and `seek` and a rewinding `reset` fail.
- `process` decodes one frame, or one metadata block, calling `write` with one
  fresh array per channel. It does not report failures: the caller reads `state`.
  The loop is: while the state is one of the first four, `process`.
- `seek dec sample` goes to an absolute sample; `write` may then get part of a
  frame. False on failure; a `` `Seek_error `` state needs `flush` or `reset`.
- `flush` drops the input buffered and looks for a frame. `reset` starts over,
  from the beginning when it can seek.
- `File.create` opens, and closes on failure.

**Encoder**

- `create` checks that there is a channel (`Invalid_data`), adds the comments
  (`Invalid_metadata` on one libFLAC refuses), then the picture as a front
  cover, and writes the header. `Failure` with libFLAC's text when it refuses the
  configuration.
- `vorbiscomment_entry_name_is_legal` and `…_value_is_legal` check beforehand.
- `process` encodes one array per channel; `Invalid_data` when their count is
  wrong. The number of samples is the first array's. `Failure` with libFLAC's
  state when a write or the encoder fails.
- `finish` writes what is left and, with `seek`, comes back to fill in total
  samples and MD5. Without it those stay unknown in the header. The encoder is
  then over. Not calling it loses the end of the stream.
- `write` gets each of libFLAC's writes whole, in fresh bytes.
- `File.create` opens for reading and writing, creates with mode 0640, and does
  not truncate (finding D19). It takes no picture.

**PCM.** `to_s16le` interleaves and clips; `from_s16le` is the reverse.

## 5. Errors

| Exception                                                             | Meaning                                                   |
| --------------------------------------------------------------------- | --------------------------------------------------------- |
| `Lost_sync`, `Bad_header`, `Frame_crc_mismatch`, `Unparseable_stream` | libFLAC's decoding errors, raised from its error callback |
| `Internal`                                                            | any other, a second STREAMINFO or comment block included  |
| `Not_flac`, `Invalid_data`, `Invalid_metadata`, `Failure`             | as above                                                  |

## 6. Blocking and concurrency

The lock is released around every libFLAC call that decodes, encodes or seeks.
libFLAC may call back from a thread of its own; that thread is registered with
the OCaml runtime on its first callback, and unregistered when it exits.

## 7. Callbacks

- Decoder `read` is asked for at most 1024 bytes at a time.
- Exceptions of callbacks are to be taken as fatal to the decoder or encoder.
  The error callback raises through libFLAC the same way.

## 8. Data transfer

Scaling, with `M` being 127, 32767, 8388607 and 2147483647 for 8, 16, 24 bits
and any other depth:

- to C: clip to [-1, 1], multiply by `M`, truncate;
- from C: divide by `M`. The lowest sample gives slightly less than -1.

Depths other than 8, 16, 24 and 32 are thus scaled as 32 bits (finding D20).

`to_s16le` and `from_s16le` scale by 32767.

## 9. Formats on the wire

All written by libFLAC: `fLaC`, STREAMINFO, comments, then the picture if any.

## 10. Demuxer plug-in

None: native FLAC has its own framing.
