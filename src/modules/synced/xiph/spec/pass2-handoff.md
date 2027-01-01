# Handoff to the normative pass

For the session that turns this as-built specification into a normative one.
Delete this file, with [findings.md](findings.md), once that is done.

## State

- Branch `xiph-spec`, stacked with `gh stack` on `flac-decoder-leak`. The
  snapshot is the commit that adds this file.
- No code was changed. Every defect in the findings is still in the code.

## Read

Only this directory, in the order of [README.md](README.md#reading-order), then
the findings. **Not the bindings' source, tests or history.** What the documents
leave open is decided on its merits, or asked. The C libraries' own
documentation, and RFC 3533, 5334, 7845 and 9639, are allowed.

## Ask first

What is frozen. Nothing below was decided:

1. The OCaml interface. Several findings cannot be fixed without changing a type:
   D9 and D15 (Opus controls), A6, A10, D13 (Speex VBR quality).
2. Package, library and installed header names, and `ocaml-ogg.h`'s contents.
3. Streams already written. The documents record what older writers produced:
   [opus.md §9](opus.md#9-formats-on-the-wire),
   [flac-ogg.md §9](flac-ogg.md#9-formats-on-the-wire).
4. The OCaml versions and C library versions supported (G9).

## Decisions that are the user's

- Who applies Opus pre-skip, gain and end trimming: the decoder, the demuxer or
  the caller (G5).
- One way to end a stream, or one per codec (A3).
- One policy for clipping, comment keys, entries without `=` and the `ENCODER`
  tag, or the codecs' differences kept (A1, A2).
- What a callback's exception does, and what the state is worth after (G3).
- Which arguments are checked (G1), and how hostile input is refused (D21, D24,
  D25, D26, D28).
- What a seek promises: where decoding resumes, what is reported, and what
  happens in Theora before a key frame (D5, D6, D7, D22, G6, G10, G11).
- Whether deprecated and unused parts stay: `eos` in Speex and Theora, Speex's
  `Wrapper`, exceptions never raised.

## Limits of this snapshot

- Run on one machine only ([README.md](README.md#how-it-was-checked)). Entries
  marked "read only" got no second reading meant to refute them.
- The files were not re-read against each other for contradictions.
- The history was not mined for known complexity. That phase reads diffs, so it
  belongs to a session other than the normative one, before it.

## Rules for the text

- Self-contained: no link out of the `xiph` directory, which is mirrored into a
  repository of its own.
- MUST, SHOULD, MAY. No function of the C stubs, no commit, no history.
- The liquidsoap side is out of scope.
- The reimplementation is a third session, which reads the normative text only.
