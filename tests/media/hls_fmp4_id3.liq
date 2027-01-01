%include "../test.liq"
%include "hls_lib.liq"

# ID3 in fMP4 `emsg` boxes: titles changing off the grid in an audio-only
# variant, the same with `id3=false`, and one with video behind libx264's
# lookahead. `whole` has a single segment: its container closes before any split.
settings.frame.video.width := 320
settings.frame.video.height := 240

dir = file.temp_dir(cleanup=true, "hls-fmp4-id3")
changes = [(0., "alpha"), (5.3, "bravo"), (9.7, "charlie")]

def track(n) =
  let (start, title) = list.nth(changes, n)
  stop =
    n + 1 < list.length(changes) ? fst(list.nth(changes, n + 1)) : (start + 4.)
  metadata.map(
    insert_missing=true,
    fun (_) -> [("title", title)],
    once(sine(duration=stop - start))
  )
end

audio = source.tracks(sequence([track(0), track(1), track(2)]))
s =
  source(
    {
      audio = audio.audio,
      metadata = audio.metadata,
      video = source.tracks(video.testsrc.ffmpeg()).video
    }
  )
clock.assign_new(sync="none", [s])

audio_only =
  %ffmpeg(
    format = "mp4",
    %audio(codec = "aac", samplerate = 44100, channels = 2),
    %video.drop
  )

audio_video =
  %ffmpeg(
    format = "mp4",
    %audio(codec = "aac", samplerate = 44100, channels = 2),
    %video(codec = "libx264", preset = "veryfast")
  )

def hls(segment_duration, variants) =
  output.file.hls(
    fallible=true,
    segment_duration=segment_duration,
    segments=100,
    segments_overhead=null,
    dir,
    variants,
    s
  )
end

o =
  hls(
    2.,
    [
      ("audio", audio_only.{id3 = true}),
      ("noid3", audio_only.{id3 = false}),
      ("video", audio_video.{id3 = true})
    ]
  )
whole = hls(100., [("whole", audio_only.{id3 = true})])

def bytes(data, start, length) =
  string.sub(encoding="ascii", data, start=start, length=length)
end

def int_at(data, start, length) =
  string.binary.to_int(little_endian=false, bytes(data, start, length))
end

# The top-level boxes of a file, in order.
def boxes(path) =
  data = file.contents(path)
  def rec scan(offset) =
    if
      offset + 8 > string.bytes.length(data)
    then
      []
    else
      size = int_at(data, offset, 4)
      hls_test.check(
        size >= 8,
        "#{path}: box of #{size} bytes at #{offset}"
      )
      [
        {type = bytes(data, offset + 4, 4), data = bytes(data, offset, size)},
        ...scan(offset + size)
      ]
    end
  end
  scan(0)
end

# ID3v2.3 writes titles as UTF-16LE.
def utf16(str) =
  string.concat(
    list.init(
      string.length(str),
      fun (i) -> string.char(string.nth(str, i)) ^ string.char(0)
    )
  )
end

# The time and title of an `emsg` box, version 1.
def tag_of(box) =
  hls_test.check(
    string.index(substring="https://aomedia.org/emsg/ID3", box.data) == 32,
    "emsg box without the ID3 scheme"
  )
  title =
    list.fold(
      fun (cur, c) ->
        string.index(substring=utf16(snd(c)), box.data) >= 0 ? snd(c) : (cur),
      "",
      changes
    )
  {
    time =
      float_of_int(int_at(box.data, 16, 8)) /
        float_of_int(int_at(box.data, 12, 4)),
    title = title
  }
end

def tags_of(boxes) =
  list.map(tag_of, list.filter(fun (b) -> b.type == "emsg", boxes))
end

# Tracks end on internal frames and segments on AAC ones.
tolerance = 0.1

def title_at(t) =
  list.fold(
    fun (cur, c) -> fst(c) <= t + tolerance ? snd(c) : (cur),
    "",
    changes
  )
end

def check_init(name, segment) =
  types = list.map(fun (b) -> b.type, boxes("#{dir}/#{segment.map}"))
  hls_test.check(
    types == ["ftyp", "moov"],
    "#{name}: init segment holds #{types}"
  )
end

def check_media(name, segment, start) =
  packets =
    hls_test.packets(init="#{dir}/#{segment.map}", "#{dir}/#{segment.uri}")
  times = list.map(fun (p) -> p.pts, packets)
  first = list.fold(fun (m, t) -> t < m ? t : (m), infinity, times)
  last = list.fold(fun (m, t) -> t > m ? t : (m), 0. - infinity, times)
  hls_test.check(
    abs(first - start) <= tolerance
    and abs(last - start - segment.duration) <= tolerance,
    "#{name}: #{segment.uri} holds #{first}s to #{last}s, announced at #{
      start
    }s for #{segment.duration}s"
  )
end

def check_tags(name, n) =
  p = hls_test.playlist("#{dir}/#{name}.m3u8")
  count = list.length(p.segments)
  hls_test.check(
    count >= n,
    "#{name}: only #{count} segments"
  )
  check_init(name, list.hd(p.segments))
  starts = hls_test.starts(p.segments)
  per_segment =
    list.map(fun (seg) -> tags_of(boxes("#{dir}/#{seg.uri}")), p.segments)
  all = list.flatten(per_segment)
  hls_test.check(
    all != [],
    "#{name}: no emsg box"
  )
  origin = list.hd(all).time

  list.iter(
    fun (c) ->
      hls_test.check(
        list.exists(
          fun (tag) ->
            tag.title == snd(c)
            and abs(tag.time - origin - fst(c)) <= tolerance,
          all
        ),
        "#{name}: no tag #{c}: #{all}"
      ),
    changes
  )

  list.iteri(
    fun (i, tags) ->
      begin
        start = list.nth(starts, i)

        # A video segment opened at the stop gets its tag after the close.
        if
          name != "video" or i + 1 < count
        then
          hls_test.check(
            tags != []
            and abs(list.hd(tags).time - origin - start) <= tolerance
            and list.hd(tags).title == title_at(start),
            "#{name}: segment #{i} starts at #{start}s with tags #{tags}"
          )
        end
      end,
    per_segment
  )
  p.segments
end

def check_audio_segments(name, segments) =
  starts = hls_test.starts(segments)
  list.iteri(
    fun (i, seg) -> check_media(name, seg, list.nth(starts, i)),
    segments
  )
end

def check() =
  check_audio_segments("audio", check_tags("audio", 6))
  check_audio_segments("whole", check_tags("whole", 1))
  ignore(check_tags("video", 3))

  noid3 = hls_test.playlist("#{dir}/noid3.m3u8").segments
  check_init("noid3", list.hd(noid3))
  check_audio_segments("noid3", noid3)
  list.iter(
    fun (seg) ->
      hls_test.check(
        tags_of(boxes("#{dir}/#{seg.uri}")) == [],
        "noid3: #{seg.uri} carries an emsg box"
      ),
    noid3
  )
  hls_test.done(50)
end

stopped = ref(0)
def on_stop() =
  if
    atomic(
      fun () ->
        begin
          stopped := stopped() + 1
          stopped()
        end
    ) ==
      2
  then
    thread.run(check)
  end
end
o.on_stop(synchronous=false, on_stop)
whole.on_stop(synchronous=false, on_stop)
