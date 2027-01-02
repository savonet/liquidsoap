# 2.0.0 (unreleased)

Complete rewrite, with a new interface. OCaml 5.2 or later is needed.

- `ogg`: breaking: `Ogg.Writer` and `Ogg.Reader` replace pages, packets and streams.
  They write and read chained streams of any of the codecs, with exact durations and
  seeking, and report what damage took away.
- `speex`, `theora`: removed.
- `vorbis`, `opus`, `flac`: breaking: an encoder is a configuration for `Ogg.Writer`,
  and a decoder is given to `Ogg.Reader`. FLAC in Ogg is `Flac_ogg`, in `flac.ogg`.
- `flac`: breaking: `Flac.Encoder` and `Flac.Decoder` take samples and return bytes,
  and the opposite, for native streams. Native streams can be searched, and go on after
  damage.
- Streams have the exact length of what was encoded.
- Callbacks no longer run inside C code, and abandoned objects are always collected.

# 1.1.1 (unreleased)

- `flac`: fix decoders never being collected when their callbacks lead back to
  them, as with `flac.decoder`.
- `flac`: raise `Not_flac` instead of crashing when a stream ends before its
  header.

# 1.1.0 (2026-12-24)

- `flac`: add `?picture` to embed a cover, raise when the encoder fails to
  initialize or write, fix truncated pages in ogg/flac, stop reading an ogg
  stream at its end.
- `opus`: breaking: the last packet is only written by `Encoder.eos`, which is no
  longer deprecated and takes `~granulepos`. `?pre_skip` defaults to the
  encoder's lookahead, add `Encoder.pre_skip`.
- `speex`: add `Encoder.encode_packet_int`.
- `theora`: add `?last` to `Encoder.encode_buffer`, add
  `Encoder.encode_packets`.

# 1.0.0 (2025-01-30)

- Initial release of the combined modules
- `ogg`: Add optional `fill` argument to decoders, used to pull more data when needed.
- `flac`: cleanup implementation and global roots, add `fill` argument to decoder to prevent use of exception to refill data.
- Others: adapted to new `fill` API from `ogg`.
