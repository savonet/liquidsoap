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
