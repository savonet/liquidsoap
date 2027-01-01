# FLAC in Ogg

The `flac.ogg` library. Sections as in [binding-contract.md](binding-contract.md).

## 1. Scope

The Ogg mapping of FLAC (RFC 9639, section 10.1), both ways.

## 2. Objects

Each link has a libFLAC state of its own, in both directions.

## 3. Types and constants

[flac.md §3](flac.md#3-types-and-constants)'s configuration and picture.

## 4. Operations

```ocaml
val encoder : ?picture:Flac.picture -> Flac.config -> Ogg.Writer.encoder
val decoder : Ogg.Reader.decoder
```

## 5. Errors

Those of `ogg`, for the configuration too. A libFLAC built without Ogg is `Invalid_configuration`.

## 6. Blocking and concurrency

As the contract.

## 7. Callbacks

Nothing.

## 8. Data transfer

As [flac.md §8](flac.md#8-data-transfer).

## 9. Formats on the wire

The first packet, 51 bytes, alone on a page of 79:

| Offset | Size | Field                                                     |
| ------ | ---- | --------------------------------------------------------- |
| 0      | 5    | `\x7fFLAC`                                                |
| 5      | 2    | mapping version, 1 and 0                                  |
| 7      | 2    | header packets after this one, big-endian; 0 when unknown |
| 9      | 4    | `fLaC`                                                    |
| 13     | 38   | the STREAMINFO block with its header                      |

Then one metadata block per packet, comments first, and one frame per packet.

## 10. Ogg mapping

Name `flac`. The granule position counts samples.

**Encoding**

- **Pages are libFLAC's own**, with the writer's serial number. libFLAC's documentation
  does not promise how it cuts its writes, so what it writes is gathered as bytes, and
  pages are found in them by their headers.
- There is therefore no `page_size` and no `page_duration` to set. libFLAC closes a page by its
  size, so silence can wait for long: ten seconds of digital silence are one page of
  about 1700 bytes.
- `finish` gives the last frame, on a page flagged EOS, and a rewrite of the first page
  with the complete STREAMINFO and a new checksum.

**Decoding**

- Recognised by `\x7fFLAC`, a major version of 1, `fLaC` at offset 9, and a STREAMINFO
  block of full length. A shorter packet is not recognised.
- Header packets are those that follow, up to the one whose block is flagged last. The
  count in the first packet is not relied on. A frame where a block is expected ends the
  headers.
- Each audio packet is a whole frame, and is decoded by itself. Its duration is in its
  header. What is not a frame, or holds more or less than one, is refused.
- **A restart keeps the headers**: decoding goes on at any frame, without a header in the
  stream.
- Pre-skip and pre-roll are 0.
- A frame whose channels, rate or depth differ from STREAMINFO's is refused.
