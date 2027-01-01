# FLAC: known complexity

What went wrong in sixteen years of binding libFLAC, from its changes, reverts and
reported problems. It is stated without the code of the time. Each entry names the rule
that answers it, and MUST have a check in a new implementation.

Counts are of separate attempts at one difficulty. They show where a fix that looks
right is the least to be trusted.

## What they have in common

libFLAC asks for its input and hands over its output by calling back. OCaml then runs
inside a C call, with a collector that moves values and a lock that C has to give and
take. Most entries of the first part come from there.

- **These faults are rare and far from their cause.** Crashes came after ten hours, or
  days, of normal use. They showed more with short tracks, as each track makes an encoder.
  Several versions were believed fixed, released, and crashed again.
- **A quiet test proves nothing.** One fault showed under one version of OCaml on the
  maintainer's machine and not under the next, and the reporter's crashed under both. The
  checks below provoke the fault instead of waiting for it.

## Part 1: callbacks and the collector

### K1. A value only C knows about

About ten attempts, from 2010 to 2024.

- **Situation**: C holds an OCaml value, such as the closure to call, a buffer, or a
  result, while OCaml code runs or memory is allocated.
- **What went wrong**: crashes in the middle of a callback, in encoding and decoding,
  once every few hours or days.
- **Why it is hard**: the value is right until a collection moves it, and a collection
  can happen at any allocation. Every value needs the protection, on every path; one
  forgotten, or one protected twice in place of another, looks the same when read.
- **How to tell**: force a minor and a full collection inside each callback, and from
  another domain meanwhile, over thousands of creations and short streams. The output is
  the same as without.
- **Answer**: [contract §7](binding-contract.md#7-callbacks) leaves one kind of callback, the
  input's, and [§6](binding-contract.md#6-blocking-and-concurrency) says how its values are
  held. Check [L7](tests.md#5-lifetime-and-concurrency).

### K2. Who holds the runtime lock

Four attempts.

- **Situation**: a callback is entered without the lock, takes it, and has several ways
  out: success, an option that is absent, no memory, an error.
- **What went wrong**: the lock taken where it had to be given, on failure paths; OCaml
  values read before taking it, if only to see whether a callback was given. Memory was
  corrupted, and the crash came elsewhere.
- **Why it is hard**: the two operations have names that are easy to swap, a read does not
  look like an access to the collector's memory, and the failure paths never run.
- **How to tell**: make each callback fail in each way it can, with other threads
  allocating. The process goes on and every object can still be used or closed.
- **Answer**: [contract §6](binding-contract.md#6-blocking-and-concurrency). Checks
  [R12, R13](tests.md#3-decoding-for-each-codec), [L6 and L7](tests.md#5-lifetime-and-concurrency).

### K3. An exception used to leave the C library

Three attempts, and one design that was given up.

- **Situation**: the input has no more data for now. The callback raises, so that the
  caller can find more and call again.
- **What went wrong**: it worked by chance on one system and crashed on another. Where it
  did not crash, what was held for the call leaked.
- **Why it is hard**: the exception jumps over the C library's frames, which were in the
  middle of a change. The library's state is then unknown, though it often looks fine.
- **How to tell**: raise from each callback at each of its calls in turn. The same exception
  comes out, memory does not grow, and the object is in the state the contract says.
- **Answer**: [contract §7](binding-contract.md#7-callbacks): the exception is kept and raised
  after the library returned, and `read` blocks instead of raising when it has to wait. Checks
  [R12](tests.md#3-decoding-for-each-codec), [L3](tests.md#5-lifetime-and-concurrency).

### K4. A thread the runtime does not know

Two attempts.

- **Situation**: a callback runs on a thread that OCaml did not start.
- **What went wrong**: memory that grew for as long as the stream played. The repair then
  had to undo the registration when each thread ended, which is another thing to get wrong.
- **Why it is hard**: whether a C library uses threads can change with its version or its
  settings, and nothing fails at once.
- **How to tell**: every callback sees the identity of the thread that made the call. An
  object used in turn from a thousand threads that end does not grow memory.
- **Answer**: [contract §6](binding-contract.md#6-blocking-and-concurrency): no library is asked
  for threads, and callbacks run on the calling thread. Check
  [L5](tests.md#5-lifetime-and-concurrency).

### K5. An object kept alive by its own callbacks

Two attempts, in opposite directions.

- **Situation**: the callbacks lead back to the decoder, as they do as soon as the caller
  keeps both in one structure. C keeps the callbacks between calls.
- **What went wrong**: nothing was ever freed: about half a megabyte for each connection to a
  server, hundreds of megabytes a day. In the other direction, a change in how the callbacks were
  dropped between calls brought crashes, and was reverted.
- **Why it is hard**: the collector cannot see through C, so the cycle looks like a use. A
  single long stream shows nothing. A test whose callbacks are simple functions passes.
- **How to tell**: drop, without closing, many decoders whose input leads back to them, both
  halfway and at the end. They are collected, and the memory of the process, not only that of
  OCaml, stays flat.
- **Answer**: [contract §2](binding-contract.md#2-objects). Checks
  [L1, L3](tests.md#5-lifetime-and-concurrency).

### K6. Releasing from the collector

Two attempts.

- **Situation**: an object that was not closed is found unreachable, and what C held has to
  go: memory, and what it had declared to the collector.
- **What went wrong**: the release called the runtime from inside a collection, which OCaml 5
  forbids. When construction failed halfway, parts were not released.
- **Why it is hard**: two kinds of things are released under different rules, and the order
  matters. Failures of construction are not tested unless on purpose.
- **How to tell**: a thousand constructions that fail, at each step where they can, then
  collections: no growth and no crash. Closing, then collecting, is harmless.
- **Answer**: [contract §2](binding-contract.md#2-objects). Checks
  [L2, L3](tests.md#5-lifetime-and-concurrency).

## Part 2: data and streams

### K7. No data, said the wrong way

Two attempts.

- **Situation**: the input returns 0 bytes.
- **What went wrong**: the library was told to go on. It asked again, forever, and memory grew.
- **Why it is hard**: "nothing" means the end for one side and "try again" for the other.
- **How to tell**: an input that ends at each byte of a file in turn. Each time, decoding ends
  in bounded time, and the input is not read again.
- **Answer**: [contract §7](binding-contract.md#7-callbacks). Checks
  [R7, R14](tests.md#3-decoding-for-each-codec).

### K8. The end of a track is not the end of the stream

Three attempts.

- **Situation**: links follow each other in Ogg. The decoder of one is out of packets.
- **What went wrong**: playback stopped after the first track, or the decoder went on and ate the
  next link's pages.
- **Why it is hard**: a codec knows its own end only. Whether more follows is known by the one who
  reads the pages.
- **How to tell**: several links, read a byte at a time and all at once: each link's exact audio,
  then one end.
- **Answer**: [reader.md §3](reader.md#3-links): the reader alone decides, and the codec sees
  packets. Checks [R2, R3](tests.md#3-decoding-for-each-codec).

### K9. How the library cuts what it writes

Three attempts.

- **Situation**: libFLAC writes Ogg pages in several pieces. The binding gave a meaning to each
  piece: a header, then a body.
- **What went wrong**: with long comments or dense audio, the pieces were cut again on the way.
  Pages came out short, which other decoders refuse, or an assertion stopped the program. It took
  a title of some length to show. Separately, the first page was sent in two places.
- **Why it is hard**: the pieces have a regular pattern in every short test, and the
  documentation does not promise it.
- **How to tell**: comments of 100 to 100000 bytes, with noise, which does not compress. A page
  walker that is not ours finds whole pages, numbered without a hole, each once.
- **Answer**: [flac-ogg.md §10](flac-ogg.md#10-ogg-mapping): pages are found by their headers.
  Check [E5](tests.md#2-encoding-for-each-codec).

### K10. A packet larger than what was asked

Two attempts.

- **Situation**: libFLAC asks for some bytes, and the packet has more. The rest is for the next
  request.
- **What went wrong**: the rest was measured against the request and not what was copied, so lengths
  went wrong. A packet reported as missing was used as if it were there.
- **Why it is hard**: most packets fit, so the second request is rare.
- **How to tell**: frames of 1 byte to several pages, at every size of read, and a stream with a
  page missing.
- **Answer**: [flac-ogg.md §10](flac-ogg.md#10-ogg-mapping): each packet is decoded whole, by itself;
  [reader.md §6](reader.md#6-damage) for what is missing. Checks
  [R2, R6](tests.md#3-decoding-for-each-codec).

### K11. Comments that are empty or not valid

Two attempts.

- **Situation**: an empty vendor string is read. A comment that FLAC refuses is written.
- **What went wrong**: a crash in both cases. The second came after two days of normal playback,
  when a file with such a tag was played.
- **Why it is hard**: the library says so by a null or a result that is easy to ignore, and tags
  come from files the caller did not make.
- **How to tell**: each kind of bad comment, and an empty vendor, a missing block and an empty list.
- **Answer**: [contract §9.2](binding-contract.md#92-comments). Checks
  [E12](tests.md#2-encoding-for-each-codec), [hostile input](tests.md#4-hostile-input).

### K12. A stream with no beginning

- **Situation**: the input ends before the stream's header is read.
- **What went wrong**: a crash, as what follows used a header that was not there.
- **Why it is hard**: the library reports that it stopped, not that it found nothing.
- **How to tell**: an empty input, and one cut at each byte of the header.
- **Answer**: [flac.md §4](flac.md#4-operations): `Not_flac`. Check
  [R14](tests.md#3-decoding-for-each-codec).

### K13. Each depth has its own mistakes

Five attempts.

- **Situation**: samples go from floats to integers of 8, 16, 24 or 32 bits, and back.
- **What went wrong**: 8 bits treated as unsigned; 24 bits missing one way, then the other; 32 bits
  offered when the library could not do it, which failed once the stream had started, with an error
  that said nothing. Values over 1 wrapped around and became loud noise.
- **Why it is hard**: a depth that is missing gives wrong audio, not an error, and ordinary music
  hardly goes over 1.
- **How to tell**: all depths, both ways, on integers at both limits; values over 1; each
  configuration refused is refused at creation, with its reason.
- **Answer**: [flac.md §3](flac.md#3-types-and-constants) and [§8](flac.md#8-data-transfer);
  [contract §8](binding-contract.md#8-data-transfer). Checks
  [E12, E14, E16](tests.md#2-encoding-for-each-codec).

## Not explained

- Memory that grew with the number of metadata changes in an Ogg FLAC stream that came over the
  network, reported in 2020. Two causes were fixed (K7, then K4) and the reporter still saw it after
  both. The report is still open. [L3](tests.md#5-lifetime-and-concurrency) has to hold for
  links in one stream as well as for separate streams.
- In 2023, the same symptom was reported with processor use growing too, and blamed on another
  decoder. It was closed without a cause.
