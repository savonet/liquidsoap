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

def tags_of(path) =
  hls_test.emsg_tags(titles=list.map(snd, changes), path)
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
  types = list.map(fun (b) -> b.type, hls_test.boxes("#{dir}/#{segment.map}"))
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
  per_segment = list.map(fun (seg) -> tags_of("#{dir}/#{seg.uri}"), p.segments)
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
        tags_of("#{dir}/#{seg.uri}") == [],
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
