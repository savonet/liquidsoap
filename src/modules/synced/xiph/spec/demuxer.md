# Ogg demuxer

The `ogg.decoder` library: one physical stream in, decoded audio and video out,
with any set of registered codecs. Pure OCaml, over [ogg.md](ogg.md). Not
thread-safe.

## 1. Interface

```ocaml
type t
type callbacks = {
  read : bytes -> int -> int -> int;
  seek : (int -> int) option;
  tell : (unit -> int) option;
}
type track =
    Audio_track of (string * nativeint)
  | Video_track of (string * nativeint)
type standard_tracks = {
  mutable audio_track : track option;
  mutable video_track : track option;
}
type metadata = string * (string * string) list
type audio_info = { channels : int; sample_rate : int; }
type audio_data = float array array
type audio_ba_data =
    (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t array
type video_plane =
    (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t
type video_format = Yuvj_420 | Yuvj_422 | Yuvj_444
type video_info = {
  fps_numerator : int;
  fps_denominator : int;
  width : int;
  height : int;
}
type video_data = {
  format : video_format;
  frame_width : int;
  frame_height : int;
  y_stride : int;
  uv_stride : int;
  y : video_plane;
  u : video_plane;
  v : video_plane;
}
exception Invalid_stream
exception Not_available
exception End_of_stream
val init : ?log:(string -> unit) -> callbacks -> t
val init_from_file : ?log:(string -> unit) -> string -> t * Unix.file_descr
val init_from_fd : ?log:(string -> unit) -> Unix.file_descr -> t
val get_ogg_sync : t -> Ogg.Sync.t
val reset : t -> unit
val abort : t -> unit
val eos : t -> bool
val get_tracks : t -> track list
val get_standard_tracks : t -> standard_tracks
val update_standard_tracks : t -> standard_tracks -> unit
val drop_track : t -> track -> unit
val audio_info : t -> track -> audio_info * metadata
val can_decode_ba : t -> track -> bool
val video_info : t -> track -> video_info * metadata
val sample_rate : t -> track -> int * int
val get_track_position : t -> track -> float
val get_position : t -> float
val can_seek : t -> bool
val seek : ?relative:bool -> t -> float -> float
val decode_audio : t -> track -> (audio_data -> unit) -> unit
val decode_audio_ba : t -> track -> (audio_ba_data -> unit) -> unit
val decode_video : t -> track -> (video_data -> unit) -> unit
type ('a, 'b) decoder = {
  name : string;
  info : unit -> 'a * metadata;
  decode : ('b -> unit) -> unit;
  restart : fill:(unit -> unit) -> Ogg.Stream.stream -> unit;
  samples_of_granulepos : Int64.t -> Int64.t;
}
type decoders =
    Video of (video_info, video_data) decoder
  | Audio of (audio_info, audio_data) decoder
  | Audio_ba of (audio_info, audio_ba_data) decoder
  | Audio_both of (audio_info, audio_data) decoder *
      (audio_info, audio_ba_data) decoder
  | Unknown
type register_decoder =
    (Ogg.Stream.packet -> bool) *
    (fill:(unit -> unit) -> Ogg.Stream.stream -> decoders)
val ogg_decoders : (string, register_decoder) Hashtbl.t
```

Both audio planes are in [-1, 1]. Video planes are 8-bit planar; the three
formats differ only in chroma subsampling. `uv_stride` is the stride of both
chroma planes.

## 2. Model

- **Active streams**, by serial number: their last page has not been read.
- **Finished streams**: their last page was read, but not all their data was
  decoded.
- Each stream has its Ogg stream state, its decoder or `Unknown`, its position
  in seconds, the total of samples known from the pages read, and an index of
  those pages.
- `started` is false until the first round of headers was read.

`eos` is true when started with no active and no finished stream.

## 3. Opening and chaining

`init ?log callbacks`:

1. Read a page. While it is flagged BOS, register its logical stream and read
   the next.
   - A stream state is created with the page's serial number and the page added.
   - Each registered codec's `check` is applied to the first packet, which is
     not consumed. The first that answers true is instantiated. The order is the
     registry's hash order.
   - With no match, the stream is `Unknown`: its pages are read and dropped.
   - A serial number seen twice raises `Invalid_stream`.
2. The first page without BOS is fed as any other, which ends the step.

`init_from_file` and `init_from_fd` supply callbacks over a descriptor.
`get_ogg_sync` returns the sync state.

`reset` drops all streams and opens the next chained physical stream, from the
current point of the input. It is meant to be called when `eos` is true, and
logs otherwise. At the end of the input it raises `Ogg.End_of_stream`.

`abort` reads and drops everything up to the end of all active streams. Any
error ends it. `eos` is then true.

## 4. Feeding a page

1. If `eos`, raise the demuxer's `End_of_stream`.
2. Read a page. `Ogg.End_of_stream` if the input ends first. `Ogg.Out_of_sync`
   passes through.
3. Find its stream. None: `Invalid_stream`.
4. For a stream with a decoder, add the page, then ask the codec to convert the
   page's granule position into a total of samples. An error, or a result of 0
   or less, counts as no progress. If the total grew, index the page
   ([§6](#6-positions-and-seeking)) and keep the new total.
5. If the page is flagged EOS, the stream leaves the active set, and joins the
   finished set when it has a decoder.

## 5. Tracks and decoding

- A track is a codec name and a serial number, in `Audio_track` or
  `Video_track`. Only the serial number and the kind select it. Unknown streams
  have no track.
- `get_standard_tracks` keeps one audio and one video track and drops the others.
  "First" is hash order. `update_standard_tracks` does it again into an existing
  record, after a `reset`.
- `drop_track` makes the stream `Unknown`. It is then no longer waited for. Its
  stream goes into the active set even when it was finished.
- `audio_info`, `video_info`, `sample_rate` read pages until the codec's headers
  are complete. A video track's `sample_rate` is its frame rate as a pair.

`decode_audio`, `decode_audio_ba` and `decode_video` run one decoding step of a
track:

1. The codec is called with the consumer's callback. It calls it zero or more
   times. Before each, the track's position grows by the length of the first
   channel, or by one picture.
2. `Ogg.Not_enough_data` from the codec, on an active stream: feed a page and go
   back to 1.
3. `Ogg.Not_enough_data` or the demuxer's `End_of_stream` on a finished stream:
   the stream is removed.
4. After 3, if `eos`, raise the demuxer's `End_of_stream`. Otherwise return,
   having called nothing; the next call on that track raises `Not_found`.
5. The demuxer's `End_of_stream` from the codec on an active stream: as 4, with the
   stream kept.
6. Other errors pass through.

`decode_audio` raises `Not_available` on a track that only decodes to big
arrays, and the reverse. `can_decode_ba` tells. An `Audio_both` track has one
codec state shared by both forms, so the two can be mixed.

Any decoding step can feed pages to other streams, whose packets wait in their
stream state, without bound.

## 6. Positions and seeking

`get_track_position` is a track's position in seconds. `get_position` is the
smallest over all tracks. It raises `Not_available` when there is no stream.

`can_seek` needs both `seek` and `tell`.

**Index.** With `tell`, each page that advanced the total is indexed by its
granule position: the total before it, the samples it adds, and a byte offset
from which reading finds it. The input is read in blocks, so the offset is that
of a block: the position of the input before the last read that preceded the
page. It is at or before the page's start.

`seek ?relative dec time`:

1. `Not_available` without `seek` and `tell`, or without tracks. The demuxer's
   `End_of_stream` when `eos`. Negative targets become 0.
2. For each active track, feed pages until its total is past the target, then
   take an indexed page whose range contains it, both ends included. All of the
   data up to the target is read. The input ending first raises
   `Ogg.End_of_stream`.
3. Finished streams become active again.
4. Move the input to the smallest offset among the pages chosen, empty the sync
   state, and take the next page with `Ogg.Sync.seek`.
5. Give each track resolved in step 2 a new stream state. Drop its pages until the chosen one,
   recognised by its granule position; add it and all that follow.
6. Skip packets of the track while the samples they add stay short of the
   target. Only the last packet of a page has a granule position, so this skips
   to the last packet of the chosen page at most.
7. Call the codec's `restart` with the new stream state.
8. Set positions, and return the smallest, or its difference from the position
   before the call when `relative`.

The position returned is that of the start of the chosen page; decoding resumes
near its end (finding D6). The demuxer's `End_of_stream` during a seek aborts
the physical stream first.

Step 5 stops the program if it meets a page of a stream that is not being
seeked (finding D7).

## 7. Plug-in interface

`ogg_decoders` is a global table from a name to a pair:

- `check packet`: whether the first packet of a logical stream is this codec's.
- `create ~fill os`: a decoder over that stream state. `fill ()` feeds one page
  to the demuxer, and so perhaps to `os`.

A decoder is:

| Field                   | Contract                                                                                      |
| ----------------------- | --------------------------------------------------------------------------------------------- |
| `name`                  | shown in tracks                                                                               |
| `info ()`               | format and comments; may pull header packets; raises `Ogg.Not_enough_data` to be called again |
| `decode f`              | decodes some data into `f`; raises `Ogg.Not_enough_data` when it needs a page                 |
| `restart ~fill os`      | after a seek: read from `os`, whose next packet is audio or video, not a header               |
| `samples_of_granulepos` | total of samples, or pictures, at a granule position                                          |

Headers already pulled must be kept across an `Ogg.Not_enough_data`, as the
packets are gone.

| Codec  | Kind         | `info` and `decode` ask through | `samples_of_granulepos` |
| ------ | ------------ | ------------------------------- | ----------------------- |
| Vorbis | `Audio_both` | `Ogg.Not_enough_data`           | identity                |
| Opus   | `Audio_both` | `Ogg.Not_enough_data`           | identity                |
| Speex  | `Audio`      | `Ogg.Not_enough_data`           | identity                |
| Theora | `Video`      | `Ogg.Not_enough_data`           | libtheora's frame index |
| FLAC   | `Audio`      | `fill`                          | identity                |

## 8. Errors

| Exception        | Meaning                                                                   |
| ---------------- | ------------------------------------------------------------------------- |
| `End_of_stream`  | every logical stream ended and was decoded; `reset` may find another      |
| `Invalid_stream` | a page of no known stream, or a serial number opened twice                |
| `Not_available`  | the operation does not apply: no seeking, no such form of data, no stream |
| `Not_found`      | no such track                                                             |

The demuxer's `End_of_stream` and `Ogg.End_of_stream`, the end of the input, are
two exceptions.
