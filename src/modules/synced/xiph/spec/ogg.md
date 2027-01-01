# Ogg framing

The part of `ogg` under the writer and the reader: bytes to pages, pages to packets,
and back. It is there for codec packages. Callers use [writer.md](writer.md) and
[reader.md](reader.md).

## 1. Values

```ocaml
type packet = { data : string; granulepos : int64; bos : bool; eos : bool }
type page = { bytes : string; granulepos : int64 }
```

Packets and pages are plain, immutable values. A codec package builds whatever its C
library wants from them, and needs nothing of libogg's states.

Page layout, for reference:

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

A page is at most 65307 bytes. Serial numbers are compared as 32-bit values.

## 2. Bytes to pages

- A page is accepted only when whole, of version 0, and with the right checksum.
- Bytes that are not a page are dropped. The search goes on **in the bytes already
  held** before more are read: a page that is in the buffer MUST be found.
- Dropping bytes is reported to the layer above, with the page that follows.

## 3. Pages to packets

- The pages of one logical stream give its packets in order.
- A page number that does not follow the last one is a hole. So is a continued page
  with no packet begun before it. The unfinished packet is dropped, and so is the end
  of a packet whose beginning is missing. Whole packets on the page are kept.
- **A packet is at most `max_packet_size` bytes**, 32 MiB recommended. It protects
  memory: nothing else bounds a packet that never ends. 32 MiB holds the largest FLAC
  metadata block, 16 MiB. A longer one is dropped as damage.

## 4. Pager: packets to pages

It turns one logical stream's packets into pages. A page closes:

- after the first header packet, which is alone on its page;
- after the last header packet, so that audio starts on a page of its own;
- when it holds `page_size` bytes of body or 255 segments;
- before a packet that would make it last more than `page_duration`, counted from the
  end of the previous page; a packet longer than that is alone;
- after the packet flagged EOS.

The caller of a codec that uses the pager sets its parameters with the codec's configuration:

| Parameter       | Default | Range      | Why                                                                                    |
| --------------- | ------- | ---------- | -------------------------------------------------------------------------------------- |
| `page_size`     | 4096    | 1 to 65025 | overhead against delay                                                                 |
| `page_duration` | 1 s     | over 0     | silence compresses to almost nothing, and a page closed by size alone can take minutes |

- Header pages have granule position 0. Any other page has that of the last packet
  ending on it, or -1.
- **A stream MUST end on a page that carries its last packet, flagged EOS.** A page
  with no packet MUST NOT be written.
- The first page is flagged BOS, and page numbers count from 0.

## 5. Serial numbers

- A writer draws its first serial number at random on 32 bits, from a generator seeded
  by the system. Each further link takes the next number, modulo 2^32.

Serial numbers MUST differ between all links of a physical stream (RFC 3533). Counting
makes that exact within a writer, without remembering any. The random start makes it
likely when outputs are joined together.
