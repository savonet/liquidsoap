# Handoff: reimplementation

For a new session, which MUST NOT have read the old code. Delete this file at the end.

- **Branch**: `xiph-spec`, specification complete at `59c715114`.
- **Start with** [README.md](README.md), then its reading order. Each layer has its
  checks pass before the next starts.

## What may be read

- The normative documents and [flac-known-complexity.md](flac-known-complexity.md). Each of
  its entries becomes a check, seen to fail on a build broken on purpose.
- Build metadata: dune and opam files, CI workflows, toolchain configuration.
- Data: audio files, and streams that older versions wrote.
- The public documentation of libogg, libvorbis, libopus and libFLAC, and RFC 3533, 5334,
  7845 and 9639.

## What may not

- The old bindings: sources, tests, examples, git history, other branches, the `savonet`
  repositories of each binding, and the copies installed in opam switches.
- Liquidsoap's own code that uses them, until the bindings are complete and their checks pass.
- Earlier versions of these documents, which describe the old code.

Start by removing the old sources on a new branch, so that a search cannot land on them.
Give every agent these same limits.

## Acceptance

Streams that older versions wrote MUST play, all but Ogg FLAC pages cut short, which are
damage: the list is in [tests.md §3](tests.md#3-decoding-for-each-codec).

## Decided by the user

- The OCaml interface, the package contents and the C header are free to change. One package
  per codec, and native FLAC apart from FLAC in Ogg.
- All Ogg handling is in the bindings.
- Speex and Theora are dropped. OCaml 5.2 and later.

## Not verified

- The minimum versions of libopus (1.3) and libvorbis (1.3.6) are from memory.
- No one but the author has reviewed these documents.

## Afterwards

- Liquidsoap moves to the new interface. Its own encoder specification still covers Speex
  and Theora.
- It has to restart its rate converter when a link changes format, and decline an Ogg file
  with video when another decoder can play it.
- When the rebuild is complete and committed, compare it with the old code, and report
  departures, decisions, regressions and the difference in structure.

When a document is wrong or silent, fix it first, then implement. Do not look at what the old
code did. Ask the user before each commit and each push.
