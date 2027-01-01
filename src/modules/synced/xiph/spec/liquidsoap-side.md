# The liquidsoap side

How liquidsoap uses these bindings today, read from its code. Liquidsoap is
practically their only user, and the boundary between the two can move. This
document describes both sides of it, without judging: what looks wrong is in
[Findings](#9-findings), cited as "finding L1". "Finding D1" and the like are in
[findings.md](findings.md).

Words are those of [README.md](README.md#vocabulary), and:

| Word      | Meaning                                                                                          |
| --------- | ------------------------------------------------------------------------------------------------ |
| link      | A group of logical streams that begin together and have all ended before the next group begins   |
| tick      | Liquidsoap's time unit. Its rate is a common multiple of the audio and video rates               |
| piece     | What an encoder is given at once: a frame of liquidsoap, or a part of one, cut at metadata       |
| held page | A closed page the muxer keeps because it ends after the last position written                    |
| writer    | One encoder instance, feeding one output or, for some outputs, one listener                      |
| track     | In §2, one logical stream of the muxer. Elsewhere, what liquidsoap plays between two track marks |

1. [Inventory](#1-inventory)
2. [The Ogg muxer](#2-the-ogg-muxer)
3. [Codec adaptations for encoding](#3-codec-adaptations-for-encoding)
4. [Decoding Ogg](#4-decoding-ogg)
5. [Native FLAC](#5-native-flac)
6. [Concurrency and lifetime](#6-concurrency-and-lifetime)
7. [Tests](#7-tests)
8. [The seam](#8-the-seam)
9. [Findings](#9-findings)

## 1. Inventory

### 1.1 Who uses what

| Feature                                                          | Liquidsoap code                                     | Libraries                                  |
| ---------------------------------------------------------------- | --------------------------------------------------- | ------------------------------------------ |
| Ogg muxer                                                        | `Ogg_muxer`                                         | `ogg`                                      |
| `%ogg(...)` writer: links, metadata, resampling                  | `Ogg_encoder`                                       | none directly, through the muxer           |
| `%vorbis`, `%vorbis.cbr`, `%vorbis.abr`                          | `Vorbis_encoder`                                    | `ogg`, `vorbis`                            |
| `%opus`                                                          | `Opus_encoder`                                      | `ogg`, `opus`                              |
| `%speex`                                                         | `Speex_encoder`                                     | `ogg`, `speex`                             |
| `%theora`                                                        | `Theora_encoder`                                    | `ogg`, `theora`                            |
| `%ogg(%flac)`                                                    | `Ogg_flac_encoder`, and a C stub over `ocaml-ogg.h` | `ogg`, `flac`, `flac.ogg`                  |
| `%flac`                                                          | `Flac_encoder`                                      | `flac`                                     |
| Ogg files and streams: detection, decoding, seeking, tags        | `Liq_ogg_decoder`                                   | `ogg`, `ogg.decoder`                       |
| Registration of each codec with the demuxer                      | `Liq_{vorbis,opus,speex,theora,flac_ogg}_decoder`   | the five `.decoder` libraries              |
| Duration of Ogg files                                            | `Vorbisduration`, `Ogg_flac_duration`               | `vorbis`, `ogg`, `flac`, `flac.ogg`        |
| Native FLAC files and streams: detection, decoding, tags, length | `Liq_flac_decoder`                                  | `flac`                                     |
| A Theora file reader in the multimedia library `mm`              | `Mm_theora`, library `mm.theora`                    | `ogg`, `theora`. Nothing uses this library |

Each codec is an optional part of liquidsoap: present when its library was found
at build time. An encoder registers in a table the Ogg writer looks up, a decoder
in the demuxer's registry. FLAC in Ogg needs both `ogg` and `flac`.

What shares no code with the bindings:

- The FFmpeg side decodes, encodes, muxes and chains Ogg with FFmpeg's own
  libraries. It competes with the bindings for the same files: the native Ogg
  decoder has priority 15, FFmpeg's 10, native FLAC's 1. So by default Ogg goes to
  the demuxer of these bindings, and FLAC files to FFmpeg when it is built in.
- A tag reader in pure OCaml parses Ogg pages and FLAC blocks by itself (§4.7).
- Outputs (files, processes, Icecast, harbor, SRT) see bytes, offsets and a
  header. They know that an Ogg MIME type takes no ICY metadata, and nothing else
  about Ogg.
- HLS refuses `%ogg` and `%flac`. No output embeds FLAC or Opus through these
  bindings in another container.

### 1.2 Usage per library

"Plug-in" means used only by the codec's demuxer plug-in or by the demuxer, which
liquidsoap drives.

**`ogg`**

| Used directly                                     | By                                                                      |
| ------------------------------------------------- | ----------------------------------------------------------------------- |
| `Stream.create` with a serial number              | muxer, Ogg FLAC duration                                                |
| `Stream.put_packet`, `flush_page`                 | Vorbis, Opus, Speex and Theora encoders; muxer                          |
| `Stream.get_page`, with and without `fill`        | muxer                                                                   |
| `Stream.eos`                                      | muxer, to know whether a codec has ended its stream                     |
| `Stream.serialno`                                 | muxer, Ogg FLAC encoder, skeleton functions                             |
| `Stream.put_page`, `peek_packet`                  | Ogg FLAC duration                                                       |
| `Page.granulepos`                                 | every encoder, to give a page its time                                  |
| `Page.pageno`                                     | muxer, to sort flushed pages                                            |
| `Page.continued`, and the body as a string        | Theora encoder, to recognise a page that starts on a key frame          |
| `Page.serialno`, `Page.bos`                       | Ogg FLAC duration                                                       |
| `Sync.create_from_file`, `read`                   | Ogg FLAC duration                                                       |
| `Not_enough_data`, `Out_of_sync`, `End_of_stream` | muxer; Ogg decoder                                                      |
| `ocaml-ogg.h`: the stream state accessor          | Ogg FLAC encoder, to set the stream state's end-of-stream field by hand |

- Plug-in only: `Sync.create`, `reset`, `seek`; `Stream.get_packet`,
  `peek_granulepos`, `skip_packet`; `Page.eos`.
- `mm.theora` only: `Bad_data`.
- Used by nobody: `Stream.terminate`, `Stream.packet_granulepos`,
  `Page.packets`, `Page.version`, `Page.set_checksum`, all of `Skeleton`, serial
  numbers drawn by `Stream.create`.

**`ogg.decoder`**

- Used: `init` and `init_from_file`, both with `log`; `get_standard_tracks`,
  `update_standard_tracks`, `drop_track`; `audio_info`, `video_info`;
  `decode_audio`, `decode_video`; `eos`, `reset`; `seek`, always relative; the
  demuxer's `End_of_stream`; the three video formats. Of the information,
  `channels`, `sample_rate`, the frame rate and the comments.
- Used by nobody: `init_from_fd`, `get_ogg_sync`, `abort`, `get_tracks`,
  `can_decode_ba`, `decode_audio_ba`, `sample_rate`, `get_track_position`,
  `get_position`, `can_seek`, absolute seeking, `width` and `height` of
  `video_info`, the codec name in a track. `Invalid_stream` and `Not_available`
  are never matched.

**`vorbis`**

| Used                                                          | By                                         |
| ------------------------------------------------------------- | ------------------------------------------ |
| `Encoder.create`, `create_vbr`                                | encoder                                    |
| `Encoder.headerout_packetout` with `encoder`                  | encoder                                    |
| `Encoder.encode_buffer_float`, `end_of_stream`                | encoder                                    |
| `File.Decoder.openfile`, `duration` for the whole file        | duration                                   |
| `Skeleton.fisbone`                                            | encoder, in a function nobody calls (§2.4) |
| `Decoder.check_packet`, `init`, `info`, `comments`, `restart` | plug-in                                    |
| `Decoder.decode_pcm`                                          | plug-in                                    |

Used by nobody: every big array form (`Decoder.decode_pcm_ba` only serves the
demuxer's unused `decode_audio_ba`), `Encoder.reset`, `headerout`, `get_channels`, `time_of_granulepos`, `tags`, every other file function.

**`opus`**

| Used                                                                                                                                                    | By       |
| ------------------------------------------------------------------------------------------------------------------------------------------------------- | -------- |
| `Encoder.create` with `comments`; default pre-skip and gain                                                                                             | encoder  |
| `Encoder.header`, `comments`, `encode_float`, `pre_skip`, `eos`                                                                                         | encoder  |
| Controls `Set_bitrate`, `Set_vbr`, `Set_vbr_constraint`, `Set_complexity`, `Set_max_bandwidth`, `Set_signal`, `Set_dtx`, `Set_phase_inversion_disabled` | encoder  |
| `Opus_decoder.decoder_samplerate`, a global reference                                                                                                   | start-up |
| `Decoder.check_packet`, `create`, `comments`, `channels`, `decode_float`                                                                                | plug-in  |
| `recommended_frame_size`                                                                                                                                | plug-in  |

Used by nobody: every `Get_…` control, `Reset_state`, `Set_application`,
`Set_bandwidth`, `Set_force_channels`, `Set_inband_fec`, `Set_lsb_depth`,
`Set_packet_loss_perc`, decoder controls, `decode_fec`, the big array forms (the
decoder's only serves `decode_audio_ba`), `version_string`.

**`speex`**

| Used                                                                                                                | By                                  |
| ------------------------------------------------------------------------------------------------------------------- | ----------------------------------- |
| `Header.init`, `encode_header_packetout`                                                                            | encoder                             |
| `Encoder.init`, `encode_packet_int`, `get` of the frame size                                                        | encoder                             |
| `Encoder.set` of VBR, VBR quality, ABR, bit rate, quality, complexity, DTX, VAD, sampling rate                      | encoder                             |
| `Skeleton.fisbone`                                                                                                  | encoder, in a function nobody calls |
| `Header.header_of_packet`, `comments_of_packet`; `Decoder.init`, `set`, `decode_int_feed`, `decode_int_feed_stereo` | plug-in                             |

Used by nobody: the page functions of the encoder, its `eos`, `encode_header`,
the float and list forms of the decoder, `Wrapper`, every other control.

**`theora`**

| Used                                                                                        | By                                  |
| ------------------------------------------------------------------------------------------- | ----------------------------------- |
| `Encoder.create`, `encode_header`, `encode_packets`, `frames_of_granulepos`                 | encoder                             |
| `is_keyframe`, `version_number`, `default_granule_shift`                                    | encoder                             |
| `Skeleton.fisbone`                                                                          | encoder, in a function nobody calls |
| `Decoder.check`, `create`, `headerin`, `get_yuv`, `frames_of_granulepos`; `Duplicate_frame` | plug-in                             |

Used by nobody: `encode_page`, `encode_buffer`, `Encoder.eos`, `version_string`.

**`flac`**

| Used                                                                                        | By                                           |
| ------------------------------------------------------------------------------------------- | -------------------------------------------- |
| `Decoder.create`, with `seek`, `tell`, `length` when the input has them; `process`, `state` | native decoder; plug-in                      |
| `Decoder.seek`                                                                              | native decoder                               |
| `Decoder.flush`                                                                             | native decoder; plug-in                      |
| `Decoder.Not_flac`                                                                          | Ogg FLAC duration, to refuse an empty packet |
| `Decoder.File.create_from_fd`, for its information and comments                             | native detection, tags and duration          |
| `Encoder.create`, with `comments`, `picture`, `seek`, `tell`                                | native encoder                               |
| `Encoder.process`, `finish`                                                                 | both encoders                                |
| `Encoder.vorbiscomment_entry_name_is_legal`, `…_value_is_legal`                             | native encoder                               |

Used by nobody: `Decoder.reset`, the `eof` callback, `File.create` of both sides,
`Encoder.File`, `to_s16le`, `from_s16le`, `total_samples` of the encoder.

**`flac.ogg`**

| Used                             | By                                  |
| -------------------------------- | ----------------------------------- |
| `Encoder.create`, `first_pages`  | Ogg FLAC encoder                    |
| `Decoder.check_packet`, `create` | Ogg FLAC duration; plug-in          |
| `Skeleton.fisbone`               | encoder, in a function nobody calls |

No big array form of any library is used for audio. It is always one float array per
channel. Video planes are big arrays, as the bindings have no other form.

## 2. The Ogg muxer

### 2.1 Model

One muxer writes one physical stream, for the life of a writer. It owns:

- a **state**: beginning, streaming or ended;
- a table of the **tracks** of the current link that have not ended, by serial
  number;
- a **position**: the end time, in seconds from the link's start, of the last
  held page written;
- the **output**: bytes ready to be taken;
- the **header**: a copy of the link's header pages;
- the offsets, in the output, of the current link's first page and of the video
  pages a reader can start at.

A track owns an Ogg stream state, a queue of closed pages, at most one held page,
its optional page fill, and the functions its codec supplied:

| Function           | Role                                                                        |
| ------------------ | --------------------------------------------------------------------------- |
| first page         | submits the identification packet and returns its page                      |
| other header pages | returned as a list                                                          |
| encode             | takes samples or images, submits packets to the stream state, or adds pages |
| end of a page      | the time at which a page ends, in seconds, or "unknown"                     |
| end of stream      | submits the last packets, or returns the last pages                         |
| access point       | for video: whether a page starts on a key frame                             |
| skeleton packet    | supplied by every codec, never called                                       |

Times are floats in seconds. They come from the granule position and the codec's
rate. A page with granule position -1, where no packet ends, has an unknown time.

Transitions:

| From      | Event                 | To                                                          |
| --------- | --------------------- | ----------------------------------------------------------- |
| beginning | tracks started        | streaming                                                   |
| streaming | every track has ended | ended                                                       |
| ended     | a track is registered | beginning                                                   |
| beginning | every track has ended | ended, after starting with what is registered, even nothing |

Registering while streaming, and encoding when ended, are usage errors. Encoding
in the beginning state starts the tracks first.

### 2.2 Registering tracks and ordering headers

1. Registering a track draws a serial number (§2.7), creates the stream state,
   asks the codec for its first page, and writes it at once. First pages are
   therefore in registration order: video, then audio. All precede anything else
   of the link.
2. Starting the tracks asks each for its other header pages and writes them, one
   track after the other, in the table's hash order. The serial numbers are random,
   so this order changes from run to run.
3. Everything written in 1 and 2 is also copied to the header.

A Vorbis, Opus, Speex or Theora track puts its remaining header packets in the
stream state and flushes it. The first data packet thus starts a new page. An Ogg
FLAC track returns the pages libFLAC wrote at creation, the first one in 1.

### 2.3 Encoding and interleaving

Encoding gives samples or images to one track's codec, then runs this once for
that track, called "the source" below:

1. If every track of the table has a held page, write the one that ends first.
   Its end becomes the position. On equal ends, the last in hash order goes
   first.
2. If the source still has a held page and there is more than one track, stop.
3. Take the source's next page: from its queue, else from its stream state with
   the page fill. None is due: stop.
4. If the page's end is unknown, or not after the position, write it and go back
   to 1.
5. Otherwise it becomes the source's held page. Stop.
6. In all cases, a track that has ended, with no held page, no queued page and
   nothing left in its stream state, then leaves the table. The others no longer
   wait for it.

Consequences:

- Pages of a track keep their order. Between tracks, held pages go out by end
  time. A page that ends at or before the position goes out at once.
- A track waits for every other. With a still image, the audio waits until the
  video closes a page: 4 KB, 255 segments, or a key frame.
- With one track, a closed page waits for the next call, not for the next page.
- One call writes at most one held page. A lone track's pages all end after the
  position, so a call writes one page, whatever was produced (finding L1).

### 2.4 Skeleton

None is written. Each codec except Opus supplies a `fisbone`, but the muxer never
asks for it and writes no `fishead`. A test's comment says why: a skeleton made a
link of its own at the start of files with audio and video, which a common reader
refused.

### 2.5 Pages and latency

- The fill of a page is the track's `bytes_per_page`, or libogg's default of about
  4 KB ([ogg.md §4](ogg.md#4-stream-packets-and-pages)). It does not apply to FLAC,
  whose pages are libFLAC's.
- There is no time limit: a page closes when it is full, at a key frame, or at the
  end of its stream. Near silence can take long to fill 4 KB or 255 segments.
- Before a key frame, the Theora track flushes its stream state, so the key frame
  starts a page. These pages go to the track's queue.
- The output can therefore lag by: the codec's own delay, a page being filled, and
  the held page.

### 2.6 Ending

Ending a track: start the link if it was not; if its stream state is not flagged
ended, call the codec's end function and queue the pages it returns; then run
§2.3 for it. The flag is how the muxer knows that the codec has already ended it.

Ending the link:

1. End every track, again and again, until the table is empty. This drains queues
   and held pages in the order of §2.3.
2. Empty the header, put the position back to 0, and enter the ended state.

How each codec ends its stream is in §3. All end on a page that carries the last
packet, the EOS flag and the exact length.

### 2.7 Links, metadata and serial numbers

A link is started for the first piece, and after each in-band metadata.

- Metadata is offered to the writer with the piece it labels. It is dropped when
  empty after the export filter, or equal to what the stream carries.
- On accepted metadata the writer ends the link, then registers new tracks with new
  codec states and the new comments. The new first pages are written at once, the
  other headers at the next piece. Nothing reaches the output's sink before that
  piece.
- The sample rate converter is kept from one link to the next, undrained, so that a
  link does not start on a cold filter. Its samples in flight go to the next link.
- A new link always restarts at granule position 0 and page number 0.
- When metadata comes before any piece, the writer ends an empty muxer, which
  writes nothing.
- A track mark alone starts nothing.

Serial numbers are random on 32 bits, as RFC 3533 wants, from a generator seeded by
the system and shared by all muxers behind a lock. One is drawn again while it
equals one of the current or the previous link. Older serial numbers of the same
stream are not remembered. This replaces the bindings' own
draw, which is not seeded (finding A8).

### 2.8 What late readers get

- The header is the header pages of the current link, all tracks together. It is
  complete from the link's first data on, and emptied when it ends.
- After each call the writer tells where, in the bytes returned, a new link starts,
  if one does; only the last one if several.
- With video, it also tells where pages starting on a key frame begin. Such a page
  is not continued and its first byte has its two top bits clear.
- Without video, any page is an access point: audio packets are independent
  enough, and a reader skips the end of a continued packet. Every call returns
  whole pages.
- An output sends a late reader the header, then bytes from an access point, or
  bytes from a link's start. Files get the bytes alone.

An Ogg writer can continue an existing file: a new link after it is a valid chained
stream. The existing bytes are not read, so their serial numbers are not known.

### 2.9 Failures

- An exception of a codec passes through the muxer and the writer to the output,
  which fails or restarts. Nothing is undone: samples given, packets queued and
  the state of other tracks stay as they were.
- A track that left the table no longer exists: encoding for it raises
  `Not_found`, whose cause can be a codec that ended its stream by itself (finding
  L2).
- Abandoning a writer runs a normal end and drops its bytes and its errors.

## 3. Codec adaptations for encoding

### 3.1 Common

- **Shape.** At most one audio and one video stream. `%vorbis(...)` and the others
  alone mean `%ogg(%vorbis(...))`; `%flac` alone is native FLAC.
- **Start.** Lazy: no codec state exists before the first piece.
- **Rate.** Audio arrives at liquidsoap's audio rate, 44100 by default, and is
  converted to the codec's. With equal rates it is passed as is. At the writer's
  end, and only then, the converter's last samples are encoded.
- **Channels.** The count is part of the type of the source, so nothing is
  converted here. Liquidsoap knows the layouts of 1, 2 and 6 channels. They are
  passed in liquidsoap's order (finding L20).
- **Comments.** An `ENCODER` entry naming liquidsoap comes first, and an `encoder`
  key of the metadata is dropped. Vorbis lets the binding write it, last. Theora
  passes the metadata alone, and the binding adds its own `ENCODER`. Only the keys of
  the setting `settings.encoder.metadata.export` are kept: artist, title, album,
  genre, date, tracknumber, comment, track, year, dj, next, metadata_url and covers.
- **Page fill.** `bytes_per_page`, an integer that is not checked, on all codecs.
- **Delay.** Only Opus signals the encoder's delay.

"Default rate" below is liquidsoap's audio rate. Options marked "unchecked" are
passed as they are.

### 3.2 Vorbis

| Option                                                     | Values            | Default      |
| ---------------------------------------------------------- | ----------------- | ------------ |
| `quality`, for `%vorbis`                                   | -0.2 to 1         | 0.3          |
| `bitrate`, for `%vorbis.cbr`                               | kbit/s, unchecked | 128          |
| `bitrate`, `min_bitrate`, `max_bitrate`, for `%vorbis.abr` | kbit/s, unchecked | unset        |
| `samplerate`                                               | unchecked         | default rate |
| channels                                                   | unchecked         | 2            |

- A constant bit rate is a managed one with the three rates equal. An unset rate is
  passed as -1000.
- Samples go to libvorbis as they come, any number at a time. libvorbis makes the
  packets, granule positions and flags.
- End: libvorbis is told that the input ended. If the link got no audio, one sample
  of silence goes first, to avoid an empty stream.
- A page ends at its granule position over the rate.

### 3.3 Opus

| Option            | Values                                                                    | Default       |
| ----------------- | ------------------------------------------------------------------------- | ------------- |
| `application`     | `voip`, `audio`, `restricted_lowdelay`                                    | `audio`       |
| `complexity`      | 0 to 10                                                                   | libopus's     |
| `max_bandwidth`   | `narrow_band`, `medium_band`, `wide_band`, `super_wide_band`, `full_band` | libopus's     |
| `frame_size`      | 2.5, 5, 10, 20, 40, 60 ms                                                 | 20            |
| `samplerate`      | 8000, 12000, 16000, 24000, 48000                                          | 48000         |
| `bitrate`         | 1 to 512 kbit/s, `auto`, `max`                                            | `auto`        |
| `vbr`             | `none`, `constrained`, `unconstrained`                                    | `constrained` |
| `signal`          | `voice`, `music`                                                          | libopus's     |
| `dtx`             | boolean                                                                   | false         |
| `phase_inversion` | boolean                                                                   | true          |
| channels          | 1 or 2                                                                    | 2             |

- The binding wants the stream state when the encoder is created, so creation waits
  for the track's registration.
- Samples queue until a codec frame is whole. Each call to the binding encodes
  exactly one frame, and expects all of it to be used.
- The queue is liquidsoap's buffer of timed content, used here only to cut audio
  into fixed lengths.
- The pre-skip is the encoder's lookahead, as the binding reports it.
- End: silence is added so that whole frames cover the queue and the lookahead, one
  frame at least. The last packet gets the position pre-skip plus input samples, at
  48 kHz, which cuts the silence back.
- A page ends at its granule position over 48000. Pre-skip is not taken out.

### 3.4 Speex

| Option              | Values                                     | Default      |
| ------------------- | ------------------------------------------ | ------------ |
| `mode`              | `narrowband`, `wideband`, `ultra-wideband` | `narrowband` |
| `samplerate`        | unchecked, any mode                        | default rate |
| `quality`           | 0 to 10                                    | 7            |
| `vbr`               | a quality, unchecked                       | unset        |
| `abr`               | bit/s, unchecked                           | unset        |
| `frames_per_packet` | unchecked                                  | 1            |
| `complexity`        | 1 to 10                                    | libspeex's   |
| `dtx`, `vad`        | boolean                                    | false        |
| channels            | mono or stereo                             | stereo       |

- `quality`, `vbr` and `abr` exclude each other; the last given wins.
- Samples are clipped to [-1, 1], multiplied by 32767 and truncated.
- A packet is `frames_per_packet` frames of the size libspeex reports. Between
  calls, 1 to one packet's worth of samples stay pending, so that the end always has
  a last packet to flag.
- Liquidsoap gives each packet its granule position: samples through its end.
- End: the pending samples are padded with silence to a packet, flagged EOS, with
  the input's length as position. The encoder's lookahead is neither drained nor
  signalled (finding L9).

### 3.5 Theora

| Option                                    | Values                              | Default           |
| ----------------------------------------- | ----------------------------------- | ----------------- |
| `quality`                                 | 0 to 63                             | 40                |
| `bitrate`                                 | bit/s, unchecked; quality is then 0 | unset             |
| `width`, `height`                         | multiples of 16, under 1048576      | the video size    |
| `picture_width`, `picture_height`         | within the frame                    | `width`, `height` |
| `picture_x`, `picture_y`                  | as libtheora allows, checked early  | 0                 |
| `aspect_numerator`, `aspect_denominator`  | unchecked                           | 1                 |
| `keyframe_frequency`                      | unchecked                           | 64                |
| `vp3_compatible`, `buffer_delay`, `speed` | unchecked                           | libtheora's       |
| `soft_target`                             | boolean                             | false             |

- The frame rate is liquidsoap's video rate, an integer, over 1. Pixels are 4:2:0.
  Images are rendered at liquidsoap's video size and never scaled to `width` and
  `height` (finding L36).
- A size that is not a multiple of 16 fails when the link starts.
- The last image is copied and held, so that the end can flag its packet. Output is
  thus one image late.
- Before the packets of a key frame, the stream state is flushed (§2.5).
- End: the held image is encoded as the last. With none, a black one is.
- A page ends one image after the index of its granule position, over the frame
  rate; at 0 when the granule position is 0.
- A test's comment calls the Theora encoder and decoder deprecated. The
  documentation does not.

### 3.6 FLAC in Ogg

Options are those of native FLAC (§5.1), and `bytes_per_page`, without effect.

- libFLAC writes the pages, with the serial number the muxer drew. The track's Ogg
  stream state carries no packet: it holds the serial number and the ended flag.
- That flag is set from liquidsoap's own C code, through the bindings' installed
  header, because the muxer asks the stream state whether a track has ended.
- Written pages are gathered in a list behind a lock, as libFLAC can call back from
  its own threads, and given to the muxer after each call.
- Each call gives libFLAC all the samples it got, copied.
- End: as Vorbis, one sample of silence if the link had none, then `finish`.
- The total and the MD5 in the header stay unknown, files included.
- Comments are not checked (finding L3). There is no picture.

## 4. Decoding Ogg

### 4.1 Callbacks and logs

| Source                   | Read                                       | Seek, tell |
| ------------------------ | ------------------------------------------ | ---------- |
| file, playing            | the descriptor; an error reads as the end  | both       |
| file, detection and tags | the demuxer opens the file itself          | both       |
| harbor, SRT              | blocking, or raising when the peer is gone | neither    |

The demuxer's log goes to liquidsoap's debug level. The codec registry is filled
when the program is linked.

At start-up liquidsoap sets the Opus output rate for the whole process: the lowest
of 8000, 12000, 16000, 24000 and 48000 that is at least its own audio rate, else 48000.

### 4.2 Choosing a decoder and tracks

- A file is tried when its extension is `ogv`, `oga`, `ogx`, `ogg` or `opus`, or
  its MIME type an Ogg one. `spx` is not listed. A stream is chosen by MIME type
  alone.
- Detection opens the file, takes the standard tracks, and answers with the
  audio's channel count and whether there is video. A file with neither is not
  refused here. A channel count other than 1, 2 and 6 is refused.
- A file is opened anew to detect it, to read tags, for its duration, and to play.
- Playing takes what the source wants: audio, video or both. The unwanted track is
  dropped. A missing one ends decoding. Any other track was dropped when the
  standard ones were chosen, by hash order.

### 4.3 Decoding steps

Liquidsoap calls a decoding step until it has enough data. Each step:

1. On the first, set up the tracks (§4.4).
2. If every logical stream has ended, open the next link and set up again.
3. Decode one step of one track. With audio and video, the one with less data
   waiting, to bound memory.

Audio goes out as float arrays with the rate the stream announces, asked again at
each block. Liquidsoap converts rate and channels after that. Video frames are
taken whole, the picture region being ignored, and scaled to liquidsoap's size. The
planes of 4:2:2 and 4:4:4 are read as 4:2:0 (finding L37). The frame rate is
converted after.

### 4.4 Chained streams and metadata

|                            | File                                | Stream                      |
| -------------------------- | ----------------------------------- | --------------------------- |
| comments of the first link | ignored: tags are read apart (§4.7) | sent as metadata            |
| comments of the next links | sent as metadata                    | sent as metadata            |
| a new link starts          | no track mark                       | a track mark, then metadata |

- Keys are put in lower case, and `vendor` added. With two tracks, both send their
  comments.
- They are placed at the end of what is already decoded, so they fall on the first
  sample of the new link.
- When every stream of a link has ended, the demuxer raises its end of stream.
  That step returns normally, and the next one resets the demuxer. It is not done
  at once, as it needs the buffer where metadata go.
- A file is one track for liquidsoap, whatever its links. The links can change
  codec, rate and channels.

### 4.5 Errors and end

| Raised                                          | File                | Stream                         |
| ----------------------------------------------- | ------------------- | ------------------------------ |
| the demuxer's `End_of_stream`                   | next link           | next link                      |
| `Ogg.Out_of_sync`, while setting up or decoding | ends the file       | ignored; the next step goes on |
| `Ogg.Out_of_sync`, while opening                | the file is refused | ends the connection            |
| `Ogg.End_of_stream`, the end of the input       | ends the file       | ends the connection            |
| anything else, codec errors included            | ends the file       | ends the connection            |

- `Out_of_sync` is ignored on streams because an Icecast server sends a late reader
  the headers, numbered from 0, then pages from the middle. While opening, it means
  that the input is not Ogg.
- A file's normal end is the exception of opening a link that does not exist. It is
  logged as an error.
- Whatever ended a file, what was decoded before is played, then the next track
  starts. A harbor client is disconnected and a track mark added.

### 4.6 Seeking, duration, remaining time

**Seeking.** In files only, relative to what has been played.

1. Inside what is decoded and waiting, the data is skipped and the demuxer not
   called.
2. Otherwise the waiting data is dropped, and the demuxer seeks by the distance less
   the length dropped, relative to its own position.
3. The answer is the distance the demuxer reports. On either end of stream, 0.
   Other exceptions pass.

A cue-in point is a seek made before any decoding. A difference between what was
asked and answered is logged and nothing more: playing goes on from wherever the
decoder is, and cue-out is counted from the answer.

**Duration.** Found from the file, by trying these in order until one answers:

- Vorbis: libvorbisfile's total over all links;
- FLAC in Ogg: reads first pages until one is FLAC's, creates a decoder over that
  stream, and divides the header's total by its rate. Without a total it gives up;
- FFmpeg, if built in.

Opus, Speex and Theora have none here. The demuxer offers no duration.

**Remaining time.** An estimate: bytes left in the file, times the ticks decoded so
far per byte read, plus what waits. Unknown before the first read.

### 4.7 Tags of files

Two readers run on an Ogg file, and the first to give a key wins:

- the demuxer: comments of the audio track, then of the video one;
- a reader in pure OCaml, for files named `.ogg` or typed `audio/ogg`. It reads the
  first pages without the bindings: Vorbis, Opus, or FLAC by its first bytes. It
  takes one logical stream at most, pages in order. Opus version 1 only.

Keys end in lower case, and values are converted to UTF-8. With several entries of
one name, the demuxer's first one is kept, and the OCaml reader joins them with a
separator.

## 5. Native FLAC

### 5.1 Options

| Option            | Values                 | Default      |
| ----------------- | ---------------------- | ------------ |
| `bits_per_sample` | 8, 16, 24, 32          | 16           |
| `compression`     | 0 to 8                 | 5            |
| `samplerate`      | 1 to 655350            | default rate |
| channels          | 1 to 8, as types allow | 2            |

### 5.2 Encoding

There are two forms, chosen by the destination:

|                       | File that can seek, written from its start   | Anything else |
| --------------------- | -------------------------------------------- | ------------- |
| comments              | `ENCODER`, then the exported metadata        | `ENCODER`     |
| picture               | the cover found in the metadata, JPEG or PNG | none          |
| `seek` and `tell`     | given                                        | not given     |
| header totals and MD5 | completed at the end                         | left unknown  |

- A comment libFLAC would refuse is dropped and logged, name or value, before the
  encoder sees it.
- The bytes libFLAC writes at creation are kept as the stream's header and written
  with the first audio. Late readers get them, then bytes from the start of a call's
  output: libFLAC writes whole frames.
- Output is gathered in memory. When libFLAC seeks, everything gathered is written
  to the file first, then the file's position is moved. `tell` is answered from a
  count kept by liquidsoap.
- An exception while seeking is kept, later seeks do nothing, and it is raised once
  `finish` has returned. Reason: it must not leave through libFLAC.
- Metadata during the stream is ignored: native FLAC cannot carry it. On Icecast it
  is sent beside the stream.
- A new file gets a new encoder. Appending to a file is refused, as frame numbers
  would start over; the message points to Ogg FLAC.
- End: the rate converter's last samples, then `finish`.

### 5.3 Decoding

- `seek`, `tell` and `length` are given when the input has them, so for files and
  not for streams. `eof` never is.
- Creating the decoder reads the headers. The comments are ignored there; a
  stream's are lost.
- Each step: if the state is one of the four running ones, decode one frame or
  block; otherwise end. Samples reach liquidsoap from inside the call.
- `reset` is never used. `flush` is used after a failed seek, to leave the error
  state; if it fails, decoding ends.
- Any exception, a damaged frame's included, ends the file or the connection. There
  is no resynchronisation.
- The write callback given to libFLAC forwards to a consumer that each decoding step
  sets. Before the first step there is none, and samples are dropped.

**Seeking.** Liquidsoap counts the samples received. A relative seek goes to that
count plus the distance, and on success the count becomes the target and the full
distance is answered. On failure, 0.

**Duration.** The header's total over its rate; none when the total is 0.
**Remaining time.** As §4.6.
**Tags.** From the binding, and from the pure OCaml reader, which also gives the
pictures.

## 6. Concurrency and lifetime

- Liquidsoap runs on several domains, up to the number of cores. Clock ticks, which
  encode and decode files, run on any of them, and move between ticks.
- **Encoders.** A lock per writer serialises its calls. Two writers run at the same
  time on two domains. One writer's codec states are never shared, and can be
  called from a different thread each time.
- **File decoders.** Detection, tags and duration run while a request is being
  resolved, on a worker. The playing decoder can be created on one thread and used
  on another. A lock keeps seeking and decoding apart.
- **Stream decoders.** Harbor decodes in worker tasks, one at a time per
  connection, each of which can block in the read callback. SRT has a loop that
  blocks. Several connections decode at the same time.
- **Callbacks.** The read callbacks re-enter liquidsoap: they wait on sockets, log,
  write dump files, and raise. So do consumers, which convert and store samples. The
  seek callback of the native FLAC encoder writes to a file. Exceptions of a read
  callback do cross the C libraries' frames (finding G3): a harbor client that
  leaves raises from it.
- **The Opus output rate** is one global reference, set at start-up.
- **Release.** Nothing is ever released explicitly, as the bindings offer no way.
  Closing a file decoder closes the descriptor; the codec state waits for the
  collector, and is not used again. One link per song and one decoder per connection
  are left to it. Memory that grew with each Ogg FLAC stream was once a bug seen by
  users.
- Descriptors returned by convenience functions are closed by liquidsoap after
  detection, tags and duration.

## 7. Tests

By principle. "Reader" is an independent one, FFmpeg's.

| #    | Invariant                                                                                                      | Binding                                                                                                                                                     | Incidental                          |
| ---- | -------------------------------------------------------------------------------------------------------------- | ----------------------------------------------------------------------------------------------------------------------------------------------------------- | ----------------------------------- |
| TL1  | The page fill has an effect, and a file with audio and video is readable                                       | 500 bytes per page gives at least twice the pages of the default; the reader finds exactly the two codecs                                                   | counts, media length                |
| TL2  | A stream ends on the page of its last packet, at the input's length (Opus with and without DTX, Speex, Theora) | last page flagged EOS only, one segment or more, exact granule position: pre-skip plus 96000; 96000; 50th image, shift 6                                    | libtheora's choice of one key frame |
| TL3  | Opus signals the encoder's real delay                                                                          | pre-skip above 0 and under 1000                                                                                                                             | the exact value                     |
| TL4  | A chained Ogg FLAC file of three links plays to its end                                                        | the three titles in order, more than 2.9 s of 3                                                                                                             | tone, names                         |
| TL5  | Native FLAC has its full form on a file, its plain one in a process                                            | file: codec, picture, title, encoder, duration within 0.05 s; process: encoder but no title, no picture                                                     | the reader's output form            |
| TL6  | A format its destination cannot take is refused when built                                                     | appending native FLAC; a rate beyond FLAC's, literal or computed                                                                                            | messages                            |
| TL7  | A new FLAC file is valid each time an output reopens                                                           | three files, each FLAC                                                                                                                                      | the schedule                        |
| TL8  | The remaining time of native FLAC is not 0 too early; a FLAC file does not hang at its end                     | above 0 when 0.1 s is reached; three tracks in a row. The second does not force the native decoder, so FFmpeg's may run                                     | the file                            |
| TL9  | A late reader of a chained stream starts on a header (Vorbis, Opus, Ogg FLAC; a link per second)               | whole pages from the first byte; the first page begins a stream; every page belongs to the last stream begun; two changes or more; the same after a restart | timing, burst size                  |
| TL10 | Same, for one link: header first, then the stream                                                              | `\x01vorbis` at byte 28, `OpusHead` in the first 64 bytes; no ICY metadata                                                                                  | burst size                          |
| TL11 | With video, a late reader starts on a key frame                                                                | first image a key frame, not the stream's first; two images or more                                                                                         | key frame interval                  |
| TL12 | Stopping delivers the end                                                                                      | whole pages to the last byte, the last flagged EOS                                                                                                          | three pages or more                 |
| TL13 | Each listener with an encoder of its own gets a full stream                                                    | starts with a page and a Vorbis header                                                                                                                      |                                     |
| TL14 | An Ogg FLAC stream sent to harbor is decoded                                                                   | the output starts                                                                                                                                           | random media                        |
| TL15 | Vorbis over SRT: late and replaced clients decode                                                              | codec and ten packets or more; number of stream starts                                                                                                      | payload sizes                       |

- Forms older versions wrote, from the comments of these tests: an empty last page
  at one position too many (Opus, Theora, Speex); input lost after the last whole
  Opus frame or Speex packet; DTX packets dropped without their time; a pre-skip of
  3840; a first link with only a skeleton.
- The Theora encoding test from a file is disabled, as Theora is deprecated. An Ogg
  FLAC reconnection test is disabled too.
- Nothing tests: decoding Vorbis, Opus, Speex or Theora with the bindings; seeking
  in Ogg; the duration functions; damaged input; interleaving order; `%speex` and
  `%vorbis` options; a codec rate different from liquidsoap's, except by accident.
- Doubles: a page walker in the script language, a raw HTTP client, a byte-capturing
  SRT client, generated tones and blank video.

## 8. The seam

### 8.1 Rules in liquidsoap that need nothing of it

These depend only on Ogg, on a codec, or on a codec's Ogg mapping:

| Rule                                                                                                | Where described |
| --------------------------------------------------------------------------------------------------- | --------------- |
| The muxer: states, header order, interleaving, draining, header copy, link and access point offsets | §2              |
| Random serial numbers, different from the last two links'                                           | §2.7            |
| Reading every page left in a stream state                                                           | §2.6            |
| The end time of a page from its granule position, per codec                                         | §3              |
| How each codec ends, and that it never ends empty                                                   | §3              |
| Cutting input into codec frames (Opus) or packets (Speex), and keeping the remainder                | §3.3, §3.4      |
| Opus: silence to push out the lookahead, and the final position                                     | §3.3            |
| Speex: float to integer, and granule positions                                                      | §3.4            |
| Theora: one image held, flush before a key frame, recognising a key frame page                      | §3.5            |
| Ogg FLAC: gathering pages, handing over header pages, flagging the stream state ended               | §3.6            |
| Native FLAC: write and seek bookkeeping, exceptions kept until the library returns                  | §5.2            |
| Native FLAC: the count of decoded samples, and recovery after a failed seek                         | §5.3            |
| Waiting for the end of every stream, then opening the next link                                     | §4.4            |
| Ignoring a gap on a stream read from its middle                                                     | §4.5            |
| Choosing the least advanced track                                                                   | §4.3            |
| The duration of an Ogg file, per codec                                                              | §4.6            |
| The parameters a codec library accepts                                                              | §3, §5.1        |
| Reading comments without a decoder                                                                  | §4.7            |

### 8.2 What depends on liquidsoap

- Frames and ticks: cutting audio out of a frame, audio and video lengths in ticks,
  and Opus's queue, by convenience only.
- Rate, channel, pixel format and size conversion, and their settings.
- When metadata is offered, which keys are exported, the name in `ENCODER`, and
  recoding to UTF-8.
- When a link is wanted: a new piece after new metadata.
- Track marks, and that a file's links are one track while a stream's are several.
- Defaults read from settings only after the script has run: audio rate, video size
  and rate.
- The language of options, its error positions, the types of sources.
- Priorities, extensions, MIME types, logging.
- What a sink can do: seek, append, serve late readers, report a header's length.
- Error policy: what ends a track, a connection or an output.

### 8.3 What liquidsoap needs of whatever replaces the boundary

Stated as what its callers use today:

- an encoder fed with any number of samples, at any cut, or with images, and
  returning bytes;
- no output before the first data, and bytes complete at the end;
- a new link on demand, with new comments;
- the header of the current link at any time, the offset where a link starts, and
  offsets where a reader can start;
- a decoder fed by a read function, seekable or not, that gives audio, video,
  format and comments, and says when a link starts;
- a relative or absolute seek that answers where it landed, a duration, a position;
- exceptions of its own read and write functions back unharmed;
- independent use from several domains, and successive use from several threads.

### 8.4 Already decided on the liquidsoap side

Liquidsoap has a normative specification of its encoders. Its code follows it in
part. Where it asks for more than the code does, it says:

- No skeleton. Header pages of each track in registration order, video first.
- Every page closes after at most 1 s of media, or less when a live output bounds its
  delay. All pages due are written: a page waits only for a track that holds none.
- Links without data do not exist: only a piece starts one, and several offers of
  metadata before it start one, with the last. A writer that got nothing writes
  nothing. A serial number differs from all those the writer used.
- No empty input is handed to a codec except to end it, and no stream ends with an
  empty packet.
- The rate converter starts anew with each link, its delay compensated, so that a
  link decodes to exactly its input.
- Delay and padding are signalled from what the codec reports. Speex granule
  positions are less the lookahead, which is drained.
- Speex accepts the one rate of its mode: 8000, 16000, 32000. `bytes_per_page` is
  1 to 65025, 4096 by default. Average Vorbis without a rate means 128 kbit/s.
- All codecs write the same comments, liquidsoap's `ENCODER` first. Names that
  cannot be written are dropped and logged.
- Ogg FLAC pages stay libFLAC's own, whole. On a file, each link's header should be
  completed at its end.
- A configuration a library refuses is found before anything is written.
- No buffer or table is shared between encoders.

## 9. Findings

**Checked**: run with liquidsoap on macOS arm64, or with a small program over the C
library where it says so. The liquidsoap that ran had the encoders, decoders and
bindings described here, save one difference: its FLAC decoder binding was the one
before callbacks stopped keeping a decoder alive, and before a FLAC stream without a
header raised `Not_flac`. It is used by L4 and the FLAC half of L6.
**Read only**: from the code.

### Defects

| #   | What                                                                                                                                                                        | Effect                                                                                                                                                                                                                                                                 | Status                    |
| --- | --------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | ---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | ------------------------- |
| L1  | The muxer writes at most one held page per call. When a call produces more, the rest waits, without limit, until the end.                                                   | Delay and memory grow as long as the stream lasts, when a piece is longer than a page: long frames, small `bytes_per_page`, FLAC at high rates. With frames of 1 s, after 16 s, 64 KB of Ogg FLAC was written against 320 KB of native FLAC. The rest came at the end. | Checked                   |
| L2  | A piece that the rate converter turns into no sample is given to Vorbis as a submission of length 0, which means the end of the input. The track ends and leaves the muxer. | The next piece raises `Not_found` and the output fails. Seen with `%vorbis(samplerate=8000)` and a track end a fraction of a sample before a frame's end. A short piece occurs at any metadata change.                                                                 | Checked                   |
| L3  | Ogg FLAC passes comments unchecked, where native FLAC drops illegal ones.                                                                                                   | `Invalid_metadata`: the output fails. Then the program crashed in a collection, while scanning global roots (finding D23 fits). Needs an exported key with an illegal name, or a value libFLAC refuses.                                                                | Checked                   |
| L4  | Seeking before the first decoding step of native FLAC: libFLAC delivers the rest of the target's frame during the seek, when nobody receives it.                            | Up to a block is missing after each cue-in point. 956 samples of 44100 Hz were lost on a cue-in at 1 s, exactly what was left of the block of 4096.                                                                                                                    | Checked                   |
| L5  | After a seek in native FLAC, the count of decoded samples is set to the target, without the samples delivered during the seek.                                              | The next relative seek lands too early by up to a block.                                                                                                                                                                                                               | Read only                 |
| L6  | Seeking in Ogg files fails or reports 0, and playing goes on from wherever the demuxer stopped (findings D5, D6, D22).                                                      | A cue-in at 1 s in a file of 5 s was reported as 0 for Vorbis and FLAC. It then played 3.4 s and 1.1 s. At 2 s with Theora, audio of a 6 s file lasted 2.7 s. Opus played the right length.                                                                            | Checked                   |
| L7  | Dropping the unwanted track, then seeking, meets finding D7's assertion when a page of that track comes first.                                                              | The seek raises. An audio source playing a video file with a cue-in is enough in principle; one try did not meet it.                                                                                                                                                   | Read only                 |
| L8  | The Speex average bit rate is set as a flag of 1, where libspeex takes the rate itself.                                                                                     | The target is 1 bit/s, so the lowest quality. Over libspeex 1.2.1, 2.5 kbit/s whatever was asked, where 8 to 11 came out when the rate was given.                                                                                                                      | Checked, C program        |
| L9  | The Speex lookahead is not drained nor signalled.                                                                                                                           | Decoded audio is late by it, and as much is lost at each link's end. 40 samples in narrowband.                                                                                                                                                                         | Read only; the 40 checked |
| L10 | The silence given to an empty Vorbis or Ogg FLAC link has liquidsoap's channel count, not the codec's.                                                                      | Ending raises when they differ. Empty links are rare: metadata is offered with a piece.                                                                                                                                                                                | Read only                 |
| L11 | `%vorbis.abr` without a rate.                                                                                                                                               | Accepted as a format, then the output fails when it starts.                                                                                                                                                                                                            | Checked                   |
| L12 | The pure OCaml tag reader checks the FLAC comment block's type with a mask that keeps the "last block" flag.                                                                | It fails on the Ogg FLAC files liquidsoap writes. The demuxer's tags remain.                                                                                                                                                                                           | Checked                   |
| L13 | Opening a file that is not Ogg with the demuxer's own function raises with the descriptor open.                                                                             | A descriptor is lost for each such file tried: 6 were open after 5 requests.                                                                                                                                                                                           | Checked                   |
| L36 | Theora's `width` and `height` are accepted when they differ from liquidsoap's video size, and the image's planes are then given with the wrong size.                        | Smaller: the image is cropped. Wider: each line continues with the next one, and the last goes past the image. Taller: `Invalid_data`, the output fails. Seen with a video of 320 by 240.                                                                              | Checked                   |
| L37 | Planes of 4:2:2 and 4:4:4 video are handed to the scaler as 4:2:0.                                                                                                          | Wrong colours.                                                                                                                                                                                                                                                         | Read only                 |

### Asymmetries

| #   | What                                                                                                                                                               | Status    |
| --- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------ | --------- |
| L14 | A file with audio and video sends the video track's comments as metadata at its start. With audio alone, the first link's comments are not sent.                   | Read only |
| L15 | `ENCODER` names liquidsoap, first, in Opus, Speex and FLAC; last in Vorbis; in Theora it names the binding, and the metadata's own key is kept.                    | Read only |
| L16 | The comments of a native FLAC stream are read and lost. Those of an Ogg stream are sent.                                                                           | Read only |
| L17 | `Out_of_sync` is survived on a stream and ends a file. Other damage, such as Vorbis's hole in data or a lost FLAC frame, ends both, although decoding could go on. | Read only |
| L18 | Tags: with several entries of one name one reader keeps the first, the other joins them.                                                                           | Read only |
| L19 | Codecs hand over what they produce in three ways: packets in the stream state, pages in a list, or both; at the end, some return pages and Vorbis returns none.    | Read only |

### Gaps

| #   | What                                                                                                                                                                                                           | Status                                  |
| --- | -------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | --------------------------------------- |
| L20 | Nobody states the channel order for 6 channels. Samples go to and come from every codec in the array's order, and Vorbis and FLAC differ.                                                                      | Read only                               |
| L21 | No page closes on time, so a quiet or still stream can hold back the others for seconds.                                                                                                                       | Read only                               |
| L22 | The order of the secondary headers is random (§2.2).                                                                                                                                                           | Read only                               |
| L23 | Ending a link removes tracks from a table while walking it.                                                                                                                                                    | Read only                               |
| L24 | Pre-skip, gain and end trimming of Opus are applied by nobody (finding G5): a file of 5 s plays 5.02 s, and a chained one gains that at each link.                                                             | Checked                                 |
| L25 | The Opus output rate follows liquidsoap's. Below 48000, the demuxer still takes granule positions, at 48 kHz, as samples at that rate: positions and seeks are then wrong by the ratio.                        | Read only                               |
| L26 | `vorbis` quality is accepted down to -0.2, where libvorbis stops at -0.1. Speex rate and VBR, Theora rates, and `bytes_per_page` are not checked. The Opus bit rate message says 5 to 512 where 1 is accepted. | Read only                               |
| L27 | By default, Speex is narrowband at 44100 Hz: a mode made for 8000.                                                                                                                                             | Read only                               |
| L28 | The duration of Ogg FLAC written by liquidsoap is not found by the bindings, as its total is unknown; that of a chained file with totals is the first link's.                                                  | Read only                               |
| L29 | The remaining time counts as decoded the bytes read by a seek. It is wrong after one.                                                                                                                          | Read only                               |
| L30 | The native demuxer comes before FFmpeg for every Ogg file, so its crashes are reached by ordinary use: a Speex file (finding D1), a Theora video (finding D2 fits).                                            | Checked, with the native decoder forced |
| L31 | After an exception in the middle of an encode or a new link, the writer's state is undefined. Nothing prevents further calls.                                                                                  | Read only                               |
| L32 | The files the bindings open by themselves are inherited by child processes, and block deletion on Windows, unlike those liquidsoap opens.                                                                      | Read only                               |
| L33 | Detection of an Ogg file without a known track succeeds with an empty content.                                                                                                                                 | Read only                               |

### Corrections to the other documents

| #   | What                                                                                                                                                                                                               | Status                            |
| --- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ | --------------------------------- |
| L34 | [ogg.md §4](ogg.md#4-stream-packets-and-pages) says that, when writing, `eos` is true once the last packet was paged. It is true as soon as that packet is submitted. The muxer relies on it, to end a codec once. | Checked, C program                |
| L35 | [opus.md §10](opus.md#10-demuxer-plug-in) says that the output rate is not exposed. It is, as a mutable reference that liquidsoap sets. Finding A9 says the same of it.                                            | Checked, by reading the interface |

### To verify

- That a seek always makes libFLAC deliver the target's frame before it returns. L4
  saw it with one version.
- Whether libFLAC calls back from other threads in the configurations used: the
  number of threads is never set.
- The channel orders of each codec, for L20.
