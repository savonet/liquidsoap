# FLAC in Ogg

The `flac.ogg` library. Sections as in
[binding-contract.md](binding-contract.md). What it does not say is
[flac.md](flac.md)'s.

## 1. Scope

The Ogg mapping of FLAC: decoding goes through `ogg` and native FLAC decoding;
encoding lets libFLAC write the pages.

## 2. Objects

- The decoder is a `Flac.Decoder.t` whose read callback serves packets.
- The encoder is a `Flac.Encoder.t` and the list of its header pages.

## 3. Types and constants

Nothing.

## 4. Operations

```ocaml
module Decoder :
  sig
    val check_packet : Ogg.Stream.packet -> bool
    val create :
      fill:(unit -> unit) ->
      write:(float array array -> unit) ->
      Ogg.Stream.stream ->
      Flac.Decoder.t * Flac.Decoder.info * Flac.Decoder.comments option
  end
module Encoder :
  sig
    type t = { encoder : Flac.Encoder.t; first_pages : Ogg.Page.t list; }
    val create :
      ?comments:(string * string) list ->
      serialno:Nativeint.t ->
      write:(Ogg.Page.t -> unit) -> Flac.Encoder.params -> t
  end
module Skeleton :
  sig
    val fisbone :
      ?start_granule:Int64.t ->
      ?headers:(string * string) list ->
      serialno:Nativeint.t -> samplerate:Int64.t -> unit -> Ogg.Stream.packet
  end
```

**Decoder.** `check_packet`: 9 bytes or more starting with `\x7fFLAC`.
`create ~fill ~write os` gives native FLAC the packets one after the other, the
first without its first 9 bytes. When `os` has no packet:

1. if its last page was added, the data ended: nothing of a next chained stream
   is read;
2. otherwise call `fill`, which adds a page to `os`, and try again;
3. `Ogg.End_of_stream` from `fill` ends the data.

**Encoder.** `create ~serialno ~write params` returns with the header written:
those pages are in `first_pages`, in order, and are not given to `write`, so that
the caller can order them among other streams. Later pages go to `write`.
libFLAC writes each page in two calls, header then body, and they are paired in
that order. `Flac.Encoder.process` and `finish` then apply. `finish` writes the
page flagged EOS.

There is no `picture`.

## 5. Errors

`Failure` with libFLAC's initialisation text, without the detail native encoding
gives (finding A7). A first packet of exactly 9 bytes passes `check_packet` and
stops `create` on an assertion (finding D21).

## 6. Blocking and concurrency

As [flac.md §6](flac.md#6-blocking-and-concurrency).

## 7. Callbacks

`fill` and `write`, both from inside libFLAC.

## 8. Data transfer

As [flac.md §8](flac.md#8-data-transfer).

## 9. Formats on the wire

The first packet is `\x7fFLAC`, major and minor version, the number of header
packets after it in two big-endian bytes, `fLaC`, then STREAMINFO. One metadata
block per packet follows, then one frame per packet. The granule position counts
samples. Only the first 5 bytes are checked when reading.

Older writers of these bindings could cut a page whose header or body was over
1024 bytes, which leaves an invalid file.

## 10. Demuxer plug-in

Name `flac`. Comments default to the vendor `Unknown vendor` and no entry. The
decoder is made on first use and asks for pages through `fill`. A state other
than the four running ones counts as `Ogg.Not_enough_data`. `restart` makes a new
decoder over the new stream state, which reads a header again (finding D22).
