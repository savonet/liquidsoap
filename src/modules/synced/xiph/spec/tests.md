# Conformance

What a test suite MUST check, by principle. Each check is one test. A check MUST have been
seen to fail on a build broken on purpose before its pass counts.

Each entry of [flac-known-complexity.md](flac-known-complexity.md) names the checks that cover it,
and says how to provoke the fault.

## 1. The suite itself

- One alias runs everything, and CI runs that alias.
- The suite counts what ran and fails when it is not what was expected. A codec that was
  not built is a failure in CI, not a skip.
- Each test on hostile input runs in a process of its own, so that a crash is a result.
- References come from another implementation: files it wrote, and its decoding of ours. A
  binding tested only against itself can be wrong both ways.
- Binding: sample counts, positions, page structure, events and their order, exceptions.
  Incidental: messages, encoded sizes, timing. Lossy audio is compared by level and
  alignment.

## 2. Encoding, for each codec

| #   | Invariant                                                                                                                                                    |
| --- | ------------------------------------------------------------------------------------------------------------------------------------------------------------ |
| E1  | Input of 1, 100, one frame less one, one frame, one frame plus one, and 100000 samples decodes to exactly that length, here and elsewhere                    |
| E2  | The same input cut differently, pieces of 0 and 1 sample included, decodes to the same audio                                                                 |
| E3  | No sample, no byte, whatever else is called                                                                                                                  |
| E4  | Audio is aligned with the input: an impulse comes out at its place, within one sample for FLAC and a few for lossy codecs                                    |
| E5  | Every page is whole with a right checksum; the first is BOS alone; audio starts on a new page; numbers follow; the last has a packet and is the only one EOS |
| E6  | After each call, no closed page is held back; with long calls and small pages, memory does not grow                                                          |
| E7  | Near silence, no page of Vorbis or Opus lasts more than `page_duration`                                                                                      |
| E8  | Several `start_link` before samples make one link, with the last comments; comments of each link are found by another reader                                 |
| E9  | `link_start` is at a BOS page; `header` and the output of any later call decode                                                                              |
| E10 | Serial numbers of 1000 links differ; those of two runs differ                                                                                                |
| E11 | Each channel of 1 to 8 comes out at its place, according to another decoder                                                                                  |
| E12 | A bad configuration is refused at creation; a bad comment before any byte, and the writer is still usable                                                    |
| E13 | Wrong channel counts, uneven arrays, offsets and lengths out of range raise `Invalid_argument`                                                               |
| E14 | NaN, infinities and values over 1 do not crash, and come out within the codec's range                                                                        |
| E15 | FLAC: the rewrite gives a file whose total and MD5 another tool verifies, on the second link of a chained file too                                           |
| E16 | FLAC: integers of every depth survive a decoding and an encoding                                                                                             |
| E17 | Opus: pages with discontinuous transmission still cover all the time                                                                                         |
| E18 | After audio, a second `finish` gives nothing, and encoding raises `Invalid_argument`                                                                         |

## 3. Decoding, for each codec

| #   | Invariant                                                                                                                                                                  |
| --- | -------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| R1  | Files of another implementation decode to its own length and audio                                                                                                         |
| R2  | Input given one byte at a time gives the same events                                                                                                                       |
| R3  | Chained links of different codecs, rates and channels: each `Link`, then its exact audio                                                                                   |
| R4  | A link with video, a skeleton or an unknown stream beside the audio plays the audio, and names the others in `others`; one without audio is `Skipped`                      |
| R5  | Headers followed by pages from the middle play without a `Gap`, and start at position 0                                                                                    |
| R6  | A missing page and a changed byte each give one `Gap` with the right length, and all the audio after; junk between whole pages costs nothing                               |
| R7  | A file cut anywhere after its headers ends with `End`, never an exception, in bounded time                                                                                 |
| R8  | A seek to 0, to the middle of a page, to a page's edge, to the last sample, to the end and beyond gives the same samples, from the time it returns, as reading up to there |
| R9  | The same in a chained file, from any link to any other, after `End`, and with other streams beside the audio                                                               |
| R10 | Seeking and `duration` in a long file read a small, bounded part of it                                                                                                     |
| R11 | In an undamaged file, `duration` equals the samples read through, and asking for it changes nothing to what follows                                                        |
| R12 | An exception of `read`, `seek` or `length` comes out the same; reading then goes on                                                                                        |
| R13 | A `read` that returns -1 or more than asked raises `Invalid_argument`                                                                                                      |
| R14 | Something that is not Ogg, or not FLAC, is refused within the probe size; so is an empty input, or one cut anywhere in its headers                                         |
| R15 | Opus: pre-skip, gain and end are applied; mono packets in a stereo stream play; a version of 2 is accepted, 16 refused                                                     |
| R16 | FLAC: a seek before the first read loses no sample; a damaged frame costs that frame only                                                                                  |
| R17 | A seek to NaN raises `Invalid_argument`, and one on an input that cannot seek `Not_seekable`; the position is kept and reading goes on                                     |

**Files that exist.** Each of these forms MUST play, all its audio included:

- Opus with a pre-skip of 3840; with no packet where there was silence;
- a stream that ends on an EOS page without a packet, one sample too far;
- a first link that holds only a skeleton;
- Ogg FLAC with the total and MD5 unknown.

Ogg FLAC with a page cut short is damage, as in R6.

## 4. Hostile input

- Random changes and cuts of valid files of each codec: only the events and exceptions of
  these documents, in bounded time and memory, under an address sanitizer.
- By hand: an empty vendor string; comment lengths of -1 and 2^31 - 1 and counts of -1 and 2^32 - 1; an empty Opus
  packet; a first FLAC packet of 9 bytes; FLAC frames with more channels than the header
  says; a packet that never ends; granule positions at both ends of 64 bits; links that
  share a serial number.

## 5. Lifetime and concurrency

| #   | Invariant                                                                                                                                                                       |
| --- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| L1  | Objects dropped without `close` are collected, with callbacks that lead back to them too                                                                                        |
| L2  | `close` frees at once, twice is harmless, and use afterwards raises `Closed`                                                                                                    |
| L3  | 1000 links in one stream, 1000 objects dropped without `close`, 1000 exceptions of the input, and 1000 refused configurations and streams do not grow the memory of the process |
| L4  | Several domains that encode and decode different streams get what one alone gets                                                                                                |
| L5  | One object passed between 1000 threads that end works, and its callbacks run on the calling thread; used twice at once, or from its own callback, it raises `Busy`              |
| L6  | A domain in a long codec call does not stop the collections of the others                                                                                                       |
| L7  | A minor and a full collection forced in each callback, and from another domain meanwhile, over thousands of short streams, change no output                                     |

## 6. Doubles

- an input over a string, that can give short reads, raise or collect at a chosen call, count what is
  read, and refuse to seek;
- a page walker that does not use the bindings;
- a builder of pages and packets from bytes, with checksums;
- generators of tones, impulses, noise and silence.
