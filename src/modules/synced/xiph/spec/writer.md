# Ogg writer

Samples in, one physical stream out. Each link holds **one logical stream**. There is
thus no interleaving, no waiting between streams, and no stream to describe the
others: a skeleton MUST NOT be written.

## 1. Interface

```ocaml
type output = {
  data : string;
  link_start : int option;  (* offset in [data] *)
  rewrite : (int64 * string) option;  (* position in all the output, bytes *)
}

val create : encoder -> t
val start_link : t -> (string * string) list -> unit
val encode : t -> float array array -> int -> int -> output
val finish : t -> output
val header : t -> string
val close : t -> unit
```

`encoder` comes from a codec package, with its configuration, that of its pages included.

## 2. Links

| State                         | Event        | Effect                                                 |
| ----------------------------- | ------------ | ------------------------------------------------------ |
| idle                          | samples      | open a link with the pending comments, or none; encode |
| idle                          | `start_link` | the comments become the pending ones, replacing any    |
| idle                          | `finish`     | finished; no output                                    |
| open                          | samples      | encode                                                 |
| open                          | `start_link` | the comments become pending; the link stays open       |
| open, comments pending        | samples      | end the link, open the next, encode                    |
| open, comments pending or not | `finish`     | end the link; pending comments are dropped; finished   |

- **Only samples open a link.** Several `start_link` before them make one link, with
  the last comments. A link without audio cannot exist.
- `start_link` checks the comments, and raises `Invalid_comment` with nothing changed.
- All links of a writer have the same codec and configuration.
- Each link starts at granule position 0 with a new codec state. Nothing of one link is
  encoded in the next, and each decodes to exactly the samples given for it.

## 3. Output

- `data` is whole pages. All pages that are closed MUST be in it.
- When a link opens, `data` is: the end of the previous link, the new link's headers,
  then any page already due. `link_start` is the offset of the new link's first page.
  A call opens at most one link.
- All of `data`, in order, is the physical stream. It can follow an existing Ogg file:
  the result is a valid chained stream.

**Late readers.** `header` is the header pages of the open link, exactly as written,
and empty when none is open. A reader that gets it, then the output of any later call,
MUST be able to decode: audio packets do not need the ones before them but for a few
milliseconds, and the end of a continued packet is skipped. A reader that starts at a
`link_start` needs no header.

**Rewriting.** Some headers hold what is only known at the end of a link. Then the
output that ends the link has a `rewrite`: bytes to put in place of as many, at a
position counted from the writer's first byte. A caller whose destination can seek
SHOULD apply it. One that cannot ignores it, and the stream is valid all the same. A
rewrite is whole pages, with their checksums.

## 4. Delay

What was given and is not yet returned is, at most: the codec's unit, its delay, and
`page_duration` ([ogg.md §4](ogg.md#4-pager-packets-to-pages)). FLAC is an exception, stated in
[flac-ogg.md §10](flac-ogg.md#10-ogg-mapping).

## 5. Encoder interface

What a codec package supplies. It owns its packets, its framing and its end; the
writer owns links, serial numbers and output.

| Operation | Given                                    | Returns                                                                            |
| --------- | ---------------------------------------- | ---------------------------------------------------------------------------------- |
| start     | serial number, page parameters, comments | the header pages, and a running encoder                                            |
| encode    | samples                                  | pages closed                                                                       |
| finish    |                                          | the last pages, flagged EOS at the end, and a rewrite relative to the link, if any |
| close     |                                          |                                                                                    |

- Making the encoder value checks the configuration against the C library, and raises
  `Invalid_configuration`.
- Codecs that produce packets use the pager ([ogg.md §4](ogg.md#4-pager-packets-to-pages)).
  Pages of a C library that writes Ogg itself are taken whole, as they are.
- The writer has checked the arguments, and never calls encode without samples nor
  finish without an encode.

## 6. Failures

An exception of the codec passes through, and the writer is failed. Output of earlier
calls stays valid as a stream cut short. The caller makes a new writer to go on.
`close` without `finish` drops what was not returned.
