# Ogg writer (`%ogg`)

Part A. The native Ogg writer: one audio stream of Vorbis, Opus or FLAC per
link. It answers [encoder.md §10](encoder.md#10-implementation-files) under the
same numbers.

It relies on: the seam's vocabulary, markers, header forms, metadata and faults
([encoder.md](encoder.md)); format values and their phases
([formats.md](formats.md)); sinks ([sink.md](sink.md)); draining
([draining.md](../../source/spec/draining.md)); and the Ogg library, which owns
pages, granule positions, serial numbers, codec delay and the ends of links:
[its writer](../../../modules/synced/xiph/spec/writer.md),
[Vorbis](../../../modules/synced/xiph/spec/vorbis.md),
[Opus](../../../modules/synced/xiph/spec/opus.md) and
[FLAC in Ogg](../../../modules/synced/xiph/spec/flac-ogg.md). A **link** is one
logical stream, and one **stream** in the sense of
[encoder.md](encoder.md#vocabulary).

## 1. Format and options

- `%ogg(s)` takes exactly one of `%vorbis`, `%vorbis.cbr`, `%vorbis.abr`,
  `%opus` and `%flac`. No stream, a second one, any other sub-encoder and any
  other parameter are refused at type checking.
- `%theora` and `%speex`, alone or in `%ogg`, are refused with a message that
  names `%ffmpeg`. `%ifencoder` is false for both.
- `%vorbis(...)`, `%vorbis.cbr(...)`, `%vorbis.abr(...)` and `%opus(...)` alone
  are `%ogg(<that stream>)`. `%flac` alone is native FLAC ([flac.md](flac.md)).
- The stream decides the channel count: `format(audio=pcm(n))`.
- Printed form: `%ogg(<stream>)`.

Common to the three codecs: the channel parameters of
[formats.md §4](formats.md#4-typing), and `bytes_per_page`, 1 to 65025, by
default 4096: the size at which a page closes. It has no effect on FLAC, whose
library makes the pages.

| Name          | Parameters                                                                                                         |
| ------------- | ------------------------------------------------------------------------------------------------------------------ |
| `%vorbis`     | `quality`, -0.1 to 1, default 0.3; `samplerate`, default the frame's                                               |
| `%vorbis.cbr` | `bitrate` in kbps, default 128; `samplerate`                                                                       |
| `%vorbis.abr` | `bitrate`, `min_bitrate`, `max_bitrate` in kbps, each optional; an average of 128 when none is given; `samplerate` |
| `%opus`       | below; 1 or 2 channels                                                                                             |
| `%flac`       | those of native FLAC ([flac.md §1](flac.md#1-format-and-options))                                                  |

| `%opus` parameter | Values                                                                              | Default         |
| ----------------- | ----------------------------------------------------------------------------------- | --------------- |
| `application`     | `"voip"`, `"audio"`, `"restricted_lowdelay"`                                        | `"audio"`       |
| `complexity`      | 0 to 10                                                                             | the library's   |
| `max_bandwidth`   | `"narrow_band"`, `"medium_band"`, `"wide_band"`, `"super_wide_band"`, `"full_band"` | the library's   |
| `frame_size`      | 2.5, 5, 10, 20, 40, 60 ms                                                           | 20              |
| `samplerate`      | 8000, 12000, 16000, 24000, 48000                                                    | 48000           |
| `bitrate`         | 1 to 512 kbps, `"auto"`, `"max"`                                                    | `"auto"`        |
| `vbr`             | `"none"`, `"constrained"`, `"unconstrained"`                                        | `"constrained"` |
| `signal`          | `"voice"`, `"music"`                                                                | the library's   |
| `dtx`             | bool                                                                                | false           |
| `phase_inversion` | bool                                                                                | true            |

## 2. Declarations

Streamable, can continue, and in-band metadata: yes. Needs seekable,
segmentable, needs no byte sink, accepts delegated: no.

## 3. Creation

The codec's library is asked whether it takes the configuration when the writer
is created, before any byte: a refusal is a configuration error at the format's
position.

## 4. Input

Samples are converted to the codec's rate. The converter keeps its history
across links, so that a new link does not start on a cold filter.

## 5. Bytes and markers

- **Stream start**: at the first byte of each link, with its header pages.
- **Access points**: each output that starts no link. Outputs are whole pages.

## 6. Header forms and preambles

- One header form: the header pages of the current link.
- On a file the writer can come back to, each FLAC link's STREAMINFO is
  completed at the link's end, and writing goes on from the end of the file. On
  every other sink it keeps the values that mean unknown.
- A continuing sink gets a new link after what it holds.

## 7. Metadata

- Each link's comments are `ENCODER=` with the software's name and version,
  then the metadata in order, an `encoder` key excepted. A pair the library
  cannot write is dropped, logged at `info` with its key.
- An offer is kept until the next samples, which open its link. Several offers
  with no samples between them open one link, with the last. An offer that no
  samples follow opens none: what the rate converter still holds at the end
  belongs to the current link.

## 8. Delay and padding

Signalled by the library for each link.

## 9. End

The rate converter is drained, then the link is ended. A writer that received
no sample writes nothing.

## 10. Properties

`bitrate`: none. `encoder.extension` is `opus` for Opus, else `ogg`;
`encoder.mime` is `application/ogg`.

## 11. Live latency

A page closes at least once per second of audio. FLAC is the exception: its
library closes pages by size, so that silence is held longer.

## 12. Segmenting face

Nothing.

## 13. Delegated destination

Nothing.

## 14. Concurrency

Writers share nothing.

## 15. Faults

| Fault                                         | Class               |
| --------------------------------------------- | ------------------- |
| a parameter refused at §1                     | configuration error |
| the library refuses the configuration (§3)    | configuration error |
| the library fails on samples or at a link end | output fault        |

## 16. Tests

What the library writes is tested with it. Here:

- Each refusal of §1 fails the script and names what to use instead.
- Three tracks through each codec, at the frame's rate and at another: three
  links with their titles, and the decoded length equals the input's.
- An offer before the first samples, two in a row, and one right before the end.
- FLAC to a file: each link's STREAMINFO has its length and checksum.
- Comments with a key that cannot be written: the others are kept.
