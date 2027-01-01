# Ogg

The `ogg` library: libogg's framing. Codec-neutral. Its sections are its own.

## 1. Interface

```ocaml
exception Not_enough_data
exception Bad_data
exception Out_of_sync
exception End_of_stream
exception Internal_error
module Page :
  sig
    type t = string * string
    val serialno : t -> nativeint
    val eos : t -> bool
    val bos : t -> bool
    val continued : t -> bool
    val packets : t -> int
    val version : t -> int
    val granulepos : t -> Int64.t
    val pageno : t -> nativeint
    val set_checksum : t -> unit
  end
module Sync :
  sig
    type t
    type read = bytes -> int -> int -> int
    val create : read -> t
    val create_from_file : string -> t * Unix.file_descr
    val read : t -> Page.t
    val reset : ?read_func:read -> t -> unit
    val seek : t -> Page.t
  end
module Stream :
  sig
    type stream
    type packet
    val create : ?serial:nativeint -> unit -> stream
    val serialno : stream -> nativeint
    val eos : stream -> bool
    val terminate : stream -> Page.t list
    val get_page : ?fill:int -> stream -> Page.t
    val put_page : stream -> Page.t -> unit
    val get_packet : stream -> packet
    val peek_packet : stream -> packet
    val peek_granulepos : stream -> Int64.t
    val skip_packet : stream -> unit
    val put_packet : stream -> packet -> unit
    val flush_page : stream -> Page.t
    val packet_granulepos : packet -> Int64.t
  end
module Skeleton :
  sig
    val fishead :
      ?presentation_numerator:Int64.t ->
      ?presentation_denominator:Int64.t ->
      ?basetime_numerator:Int64.t ->
      ?basetime_denominator:Int64.t -> ?utc:Int32.t -> unit -> Stream.packet
    val eos : unit -> Stream.packet
  end
```

## 2. Pages

A page is a pair of strings, header and body. It is not opaque: any pair of
strings is accepted by the functions below, which hand it to libogg unchecked.
Nothing verifies that the header is at least 27 bytes, carries the capture
pattern, or matches the body (finding D11).

Header layout, for reference, offsets in bytes:

| Offset | Size | Field                                                      |
| ------ | ---- | ---------------------------------------------------------- |
| 0      | 4    | `OggS`                                                     |
| 4      | 1    | version, 0                                                 |
| 5      | 1    | flags: 1 continued, 2 beginning of stream, 4 end of stream |
| 6      | 8    | granule position, signed                                   |
| 14     | 4    | serial number                                              |
| 18     | 4    | page number                                                |
| 22     | 4    | checksum                                                   |
| 26     | 1    | number of segments `n`                                     |
| 27     | n    | segment sizes; their sum is the body's length              |

- `serialno`, `pageno`, `version`, `granulepos`, `bos`, `eos`, `continued` read
  a field. The serial number is read as a signed 32-bit value, so
  `0x80000005` reads as `-2147483643`.
- `packets` counts the packets that end on the page. A page holding only the
  middle of a packet counts 0 and is `continued`.
- The granule position is that of the last packet ending on the page, and -1
  when none ends there.
- `set_checksum` recomputes the checksum and writes it into the header string in
  place.

## 3. Sync: bytes to pages

A sync state holds a read function and libogg's buffer. Its read function has
the signature of `Unix.read`: buffer, offset, length, and it returns the number
of bytes read, 0 at the end.

- `create read` starts an empty state. `create_from_file` opens the file
  read-only and returns its descriptor.
- `read t` returns the next page. It takes a page from the buffer if one is
  complete, otherwise reads 4096 bytes and tries again.
  - Bytes that are not a page are dropped and `Out_of_sync` is raised, once per
    gap. The next call goes on after them.
  - When the read function returns 0, `End_of_stream` is raised. Buffered bytes
    stay, so a later call can succeed if the function then returns data.
- `seek t` returns the next page too, without raising `Out_of_sync`. After each
  attempt that yields no page, whether it needs more bytes or it has just
  dropped some, it reads 4096 more bytes before the next attempt (finding D5).
- `reset` empties the buffer, and replaces the read function if one is given. It
  does not move the underlying input.

The read function is called with the same 4096-byte buffer during one call.

## 4. Stream: packets and pages

A stream state belongs to one logical stream and is used in one direction.

`create ?serial ()` makes one. Without a serial number it draws one in
[0, 0x3FFFFFFF) from OCaml's default random generator, which the bindings never
seed (finding A8). `serialno` gives it back.

Writing:

- `put_packet` queues a packet, with the flags and granule position it carries.
  `Bad_data` on failure.
- `get_page os` returns a page when libogg decides one is due: the first packet
  of the stream alone, then about 4 KB or more of data, or the last packet of
  the stream. `get_page ~fill os` uses `fill` bytes as the threshold; 0 behaves
  as no `fill`. `Not_enough_data` when none is due.
- `flush_page` returns a page with whatever is queued, or raises
  `Not_enough_data` when nothing is. One call gives at most one page.
- `terminate os` returns every page still queued, in order, then one last page:
  header only, 27 bytes, no segment, EOS flag set, its granule position one more
  than the last packet's, its checksum right. It is how a stream is ended when
  its codec did not flag a last packet.

Worked example: packets `a` and `b` of granule position 0, each alone in the
queue, then `terminate`:

| Page | Granule position | EOS | Packets | Header + body |
| ---- | ---------------- | --- | ------- | ------------- |
| 0    | 0                | no  | 1       | 28 + 1        |
| 1    | 0                | no  | 1       | 28 + 1        |
| 2    | 1                | yes | 0       | 27 + 0        |

Reading:

- `put_page` adds a page. `Bad_data` if its serial number or version does not
  match.
- `get_packet` returns and consumes the next packet; `peek_packet` returns it;
  `peek_granulepos` returns only its granule position; `skip_packet` consumes it
  without copying it. All raise `Not_enough_data` when a page is needed and
  `Out_of_sync` when a page was missing. After `Out_of_sync` the next call goes
  on with the packets after the gap.
- A new stream state fed from the middle of a logical stream reports one
  `Out_of_sync` first.
- `eos` is true once the page carrying the EOS flag was added (reading) or the
  last packet was paged (writing). Packets may remain.

`packet_granulepos` reads a packet's granule position: -1 on every packet of a
page but the last to end there.

## 5. Errors

| Exception         | Meaning                                               |
| ----------------- | ----------------------------------------------------- |
| `Not_enough_data` | another page is needed, or no page is due             |
| `Out_of_sync`     | data was dropped or is missing; the next call goes on |
| `End_of_stream`   | the read function returned 0                          |
| `Bad_data`        | libogg refused a page or a packet                     |
| `Internal_error`  | libogg refused a packet from an Opus or Speex encoder |

## 6. Blocking and concurrency

The runtime lock is held throughout. The read function may release it.

## 7. Skeleton

A skeleton is a logical stream that describes the others: one `fishead` packet,
alone on the first page of the physical stream, one `fisbone` per described
stream, and an empty last packet. The bindings build the packets; the caller
owns the stream state and the ordering.

### 7.1 `fishead`, 64 bytes, flagged BOS, granule position 0

| Offset | Size | Field                                       |
| ------ | ---- | ------------------------------------------- |
| 0      | 8    | `fishead\0`                                 |
| 8      | 2    | major version, 3                            |
| 10     | 2    | minor version, 0                            |
| 12     | 8    | presentation time numerator, default 0      |
| 20     | 8    | presentation time denominator, default 1000 |
| 28     | 8    | base time numerator, default 0              |
| 36     | 8    | base time denominator, default 1000         |
| 44     | 4    | UTC field, default 0                        |
| 48     | 16   | zero                                        |

With the defaults:

    66697368656164000300000000000000 00000000e80300000000000000000000
    00000000e80300000000000000000000 00000000000000000000000000000000

### 7.2 `fisbone`, 52 bytes and the message headers, no flag

Built by each codec's `Skeleton.fisbone`.

| Offset | Size | Field                                      |
| ------ | ---- | ------------------------------------------ |
| 0      | 8    | `fisbone\0`                                |
| 8      | 4    | offset of the message headers, 44          |
| 12     | 4    | serial number of the described stream      |
| 16     | 4    | number of header packets                   |
| 20     | 8    | granule rate numerator                     |
| 28     | 8    | granule rate denominator                   |
| 36     | 8    | start granule, `?start_granule`, default 0 |
| 44     | 4    | preroll                                    |
| 48     | 1    | granule shift                              |
| 49     | 3    | zero                                       |
| 52     |      | message headers, each `Name: value\r\n`    |

| Codec  | Header packets             | Granule rate      | Preroll | Shift                  | Default `Content-type` |
| ------ | -------------------------- | ----------------- | ------- | ---------------------- | ---------------------- |
| Vorbis | 3                          | `samplerate` / 1  | 2       | 0                      | `audio/vorbis`         |
| Speex  | 2 + header's extra headers | header's rate / 1 | 3       | 0                      | `audio/speex`          |
| Theora | 3                          | info's frame rate | 0       | info's key frame shift | `video/theora`         |
| FLAC   | 2                          | `samplerate` / 1  | 2       | 0                      | `audio/x-flac`         |
| Opus   | no function                |                   |         |                        |                        |

Vorbis, serial number `0x01020304`, 44100 Hz:

    666973626f6e65002c00000004030201 0300000044ac00000000000001000000
    00000000000000000000000002000000 00000000436f6e74656e742d74797065
    3a20617564696f2f766f726269730d0a

`?headers` replaces the default list; the default is not added to it.

### 7.3 End

`Skeleton.eos ()` is an empty packet flagged EOS, granule position 0.
