%include "../test.liq"
%include "hls_lib.liq"

# Two files whose H.264 headers differ, copied under one title: the container
# restarts off the grid, and the replayed title opens its first segment too.
settings.ffmpeg.content.copy.relaxed_compatibility_check := true

dir = file.temp_dir(cleanup=true, "hls-fmp4-id3-restart")

def titled(s) =
  metadata.map(
    insert_missing=true,
    strip=true,
    update=false,
    fun (_) -> [("title", "same")],
    s
  )
end
s = sequence([titled(once(single(argv(1)))), titled(once(single(argv(2))))])
clock.assign_new(sync="none", [s])

o =
  output.file.hls(
    fallible=true,
    segment_duration=2.,
    segments=100,
    segments_overhead=null,
    dir,
    [
      ("video", %ffmpeg(format = "mp4", %audio.drop, %video.copy).{id3 = true}),
      ("both", %ffmpeg(format = "mp4", %audio.copy, %video.copy).{id3 = true})
    ],
    s
  )

def check_variant(name) =
  segments = hls_test.playlist("#{dir}/#{name}.m3u8").segments
  hls_test.check(
    list.exists(fun (seg) -> seg.discontinuous, segments),
    "#{name}: the container did not restart"
  )
  starts = hls_test.starts(segments)
  per_segment =
    list.map(
      fun (seg) -> hls_test.emsg_tags(titles=["same"], "#{dir}/#{seg.uri}"),
      segments
    )
  hls_test.check(
    list.hd(per_segment) != [],
    "#{name}: no tag in the first segment"
  )
  origin = list.hd(list.hd(per_segment)).time
  list.iteri(
    fun (i, tags) ->
      begin
        start = list.nth(starts, i)
        hls_test.check(
          list.length(tags) == 1
          and list.hd(tags).title == "same"
          and abs(list.hd(tags).time - origin - start) <= 0.1,
          "#{name}: segment #{i} starts at #{start}s with tags #{tags}, from #{
            origin
          }s"
        )
      end,
    per_segment
  )
  list.iter(
    fun (seg) ->
      begin
        types = list.map(fun (b) -> b.type, hls_test.boxes("#{dir}/#{seg.map}"))
        hls_test.check(
          types == ["ftyp", "moov"],
          "#{name}: init segment #{seg.map} holds #{types}"
        )
      end,
    segments
  )
end

def check() =
  check_variant("video")
  check_variant("both")
  hls_test.done(40)
end

hls_test.at_first_stop(o, check)
