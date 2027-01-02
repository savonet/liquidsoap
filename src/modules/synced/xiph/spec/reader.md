# Ogg reader

One physical stream in, decoded audio out. It plays one logical stream of each link,
and ignores the others.

## 1. Interface

```ocaml
type link = {
  codec : string;
  channels : int;
  sample_rate : int;
  vendor : string;
  comments : (string * string) list;
  others : string list;  (* the link's streams that are not played *)
}

type event =
  | Link of link
  | Audio of float array array
  | Gap of int option  (* samples lost, when known *)
  | Skipped of string  (* a link that cannot be played, and why *)
  | End

exception Not_ogg
exception Unsupported of string
exception Not_seekable

val create : decoders:decoder list -> input -> t
val link : t -> link
val read : t -> event
val position : t -> float
val duration : t -> float option
val can_seek : t -> bool
val seek : t -> float -> float
val close : t -> unit
```

The caller lists the codecs it wants; there is no registry. `input` is
[binding-contract.md §7](binding-contract.md#7-callbacks)'s.

## 2. Opening

`create` returns once the headers of the first playable link are read.

- `Not_ogg` when no page starts within the first `probe_size` bytes, 65307
  recommended. That is the size of the largest page, so an Ogg stream taken from any
  point has one starting there. The limit keeps a caller from waiting on a stream
  that is something else.
- Pages before the first BOS page are dropped: they belong to a link whose headers are
  gone.
- A link that holds only a skeleton (a first packet that starts with `fishead\0`) is
  passed over.
- `Unsupported`, with the reason, when the first other link has no playable stream, or
  the input ends first.
- An exception of the input passes, and what was allocated is freed.

`create` does not seek.

## 3. Links

1. A link starts at the first BOS page, or at one that follows a page which is not BOS.
   Its BOS pages end at the first page without the flag.
2. The stream played is the first, in page order, whose first packet one of the
   decoders recognises. Decoders are tried in the order of the list.
3. Its header packets are read and given to the decoder until it is ready. Header
   packets are never decoded as audio.
4. Pages of any other serial number are dropped as they come. Nothing of them is kept but
   what `others` says.
5. The link ends at the played stream's EOS page, at the start of the next link, or at
   the end of the input. What follows an EOS page is dropped up to the next link.

- `others` names each other stream of the link, in page order, from its first packet: the
  name of the decoder that recognises it, `theora` (`\x80theora`), `skeleton`
  (`fishead\0`), or `unknown`. It is complete as soon as `create` returns or `Link` is
  given. A caller that would lose video by playing the audio alone can thus leave the
  file to another decoder.
- The same serial number in two links is accepted: a BOS page begins a link whatever
  its number.
- A later link with no playable stream, or with bad headers, gives `Skipped`, once, and
  reading goes on to the next.
- `Link` comes before the audio of a link, the first included, and also after a seek
  that lands in another link than the last one reported. The codec, rate and channels
  can change. `link` is the last one reported, or the first.

## 4. Positions and trimming

Granule positions say which samples of a link count. The reader owns this for all
codecs. It works page by page, as a page's position is that of its last packet.

Each packet has a **duration** in samples, which the decoder finds without decoding. For
a page on which packets end, with position `G` and total duration `D`:

- **First audio page**: the stream starts at `G - D`. A `G` lower than `D` means, if the
  page is EOS, that it starts at 0 and ends at `G`. Otherwise the codec says whether the
  first `D - G` samples are dropped ([vorbis.md §10](vorbis.md#10-ogg-mapping)), or kept,
  the start being then under 0 ([opus.md §10](opus.md#10-ogg-mapping)).
- **Origin**: the first sample delivered. It is the start, plus the codec's pre-skip,
  whose samples are decoded and dropped. Position 0 of the link is its origin, whatever
  the granule positions are. A reader that joins a live stream thus starts at 0.
- **Middle pages**: the packets follow each other. When `G` disagrees with the count,
  `G` is right for positions, and no audio is cut or added.
- **EOS page**: audio past `G` is dropped. When `G` is beyond the audio, nothing is
  added.
- An EOS page on which no packet ends says nothing. It is accepted, and its position
  ignored.
- A position under 0, or of 2^61 or more, is "unknown". Sums MUST NOT overflow. When the
  first audio page has none, packets are counted, and the next known position says where
  the stream started.

A whole link thus gives exactly the samples its writer was given.

`position` is the time, from the start of the physical stream, of the next sample `read`
gives: the durations of the links before, and the position in the link. An input that
cannot seek counts from the first sample it gave. Lost audio counts as elapsed when its
length is known.

## 5. Reading

- `read` reads what it needs and no more, and returns one event. An `Audio` is one
  packet's or more, and never empty.
- `End` when the input ends, in the middle of a link or not. It is returned again by
  each later call.
- Memory in use MUST NOT grow with the length of the stream.

## 6. Damage

| What                                                      | Result                                                                              |
| --------------------------------------------------------- | ----------------------------------------------------------------------------------- |
| bytes that are not a page, a bad checksum, a missing page | `Gap`, if the played stream's page numbers, or its end, show that pages are missing |
| a packet the codec refuses, an empty one included         | `Gap`                                                                               |
| the same between the headers and the first audio page     | nothing: it is how a live stream is joined                                          |
| damage in headers                                         | `Skipped`; `Unsupported` for the first link                                         |
| damage in comments                                        | the stream plays ([binding-contract.md §9.2](binding-contract.md#92-comments))      |

- After a gap, the codec's state is restarted, and decoding goes on at the next whole
  packet. Positions come from the next page's granule position, which gives the length
  lost. `Gap None` when there is no next page in the link, or its position is not after
  the last. What a codec loses by being restarted is part of the gap.
- Nothing is reported for what would have been dropped: the pre-skip, or what comes before
  the sample of a seek.
- A page cut short by the end of the input is not damage.
- Damage one after the other gives one `Gap`.
- The bindings put nothing in place of what was lost.

## 7. Duration and seeking

Both need an input that can seek. `duration` is otherwise `None`, and `seek` raises
`Not_seekable`.

**Finding links.** Done once, when first needed. An end of file holds the last link's
serial numbers; each boundary before it is found by halving: a byte belongs to a link
when the first page at or after it has one of the link's serial numbers. Only a small
part of the file is read. With the same serial number in several links, the durations MAY
be wrong; the search MUST end all the same.

**Duration of a link.** The position of the last page on which a packet ends, less the
origin, less what trimming drops. `duration` is the sum over playable links.

`duration` MUST NOT disturb reading: the next `read` gives what it would have given. An
exception of the input passes, and the reader stays usable: the next operation puts the
input back where it has to be.

**`seek t`** goes to the absolute time `t`, and returns the time of the next sample
`read` will give.

1. Limit `t` to between 0 and the duration. At the duration, `read` gives `End`.
2. Find the link, and the sample in it.
3. Find, by halving on the granule positions of the played stream, a page from which
   decoding can start early enough: its first whole packet MUST be at or before the
   sample, less the codec's **pre-roll**, or be the link's first audio packet.
4. Restart the codec and decode from there, dropping everything before the sample.

- **Seeking is exact to the sample.** The position returned is `t`, limited and rounded
  to a sample. When damage at that place prevents it, it is that of the first sample
  after.
- The codec keeps its headers: they are not read again.
- No index is kept and the file is not read through.
- Other logical streams, trimmed pages and pages with no position MUST NOT stop it.
- A seek is allowed at any time, after `End` included.
- An exception of the input during a seek passes. Only `seek` and `close` are then
  allowed, until a seek succeeds; the rest raises `Failed`.

## 8. Decoder interface

What a codec package supplies. It knows packets, not pages, links, positions or
seeking.

| Operation | Given                                | Returns                                                                                                                 |
| --------- | ------------------------------------ | ----------------------------------------------------------------------------------------------------------------------- |
| name      |                                      | as in `link`                                                                                                            |
| recognise | a first packet                       | whether it is this codec's. MUST NOT raise                                                                              |
| headers   | header packets, one at a time        | "more"; ready, or ready before this packet, which is then audio: format, comments, pre-skip, pre-roll; refused, and why |
| duration  | a packet, and the one before, if any | samples it gives, or "malformed"                                                                                        |
| decode    | a packet                             | samples, or "refused"                                                                                                   |
| restart   |                                      | forgets past packets, keeps the headers                                                                                 |
| close     |                                      |                                                                                                                         |

`decode` MUST give as many samples as `duration` says. "The one before" is none for the
first audio packet and after a restart.
