# Tests

What the suite in this directory protects, by principle. Two aliases exist:
`runtest`, for FLAC only, and `xiph_citest`, which CI of the standalone
repository runs. CI does not run `runtest`.

## 1. What is checked

| #   | Subsystem | Alias         | Invariant                                                                        |
| --- | --------- | ------------- | -------------------------------------------------------------------------------- |
| T1  | FLAC      | `runtest`     | A decoder whose callbacks lead back to it is collected once nothing else uses it |
| T2  | FLAC      | `runtest`     | An input that is empty is refused as not FLAC                                    |
| T3  | FLAC Ogg  | `xiph_citest` | Every page written is whole, whatever the size of its header and body            |
| T4  | FLAC      | `xiph_citest` | A file can be encoded and decoded, native and Ogg, without an error              |
| T5  | Speex     | `xiph_citest` | A file can be decoded, then encoded, without an error                            |

**T1.** 50 streams of 44100 samples, decoded in full with a `read` that holds the
decoder. Binding: each gives 44100 samples; after three full collections all but
at most one are finalised. Incidental: the signal, the tolerance of one, which
stands for a value the compiler keeps on the stack.

**T2.** Binding: `Not_flac`, not a crash and not a decoder.

**T3.** Comments of 100, 1500, 2600, 3600 and 20000 bytes, and a second of stereo
noise. Binding, per page: starts with `OggS`; the header is 27 bytes and its
segments; the body is the sum of the segments; the last page is flagged EOS.
Noise matters because it does not compress, which makes bodies larger than the
write buffer.

**T4.** Only where `ffmpeg` is installed, which makes the input. Output is not
compared with anything.

**T5.** The input has headers and an empty last page, and no audio (finding G7).

Vorbis, Opus, Theora, `ogg` and the demuxer have no test. Their example programs
are compiled, not run.

## 2. Failure modes simulated

Empty input (T2), a page larger than the internal buffer (T3), and a reference
cycle through C roots (T1). None of: damaged or missing pages, chained streams,
several logical streams, short reads, seeking, callbacks that raise, invalid
arguments, malformed comments.

## 3. Doubles

- a read callback over a string, with short reads at the end;
- a write callback that gathers pages or bytes;
- a finalised witness to observe collection.

A harness that covers the rest also needs: a builder of pages and packets from raw
bytes, a seekable input over a string that can be made to fail or to return short
reads, reference files from another implementation, and a way to run a case in a
process of its own so that a crash is a result.
