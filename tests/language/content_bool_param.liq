%include "../test.liq"

def video_alpha(s) =
  let {video} = source.tracks(s)
  (null.get(format.description(track.format(video))?.yuv420p)).alpha
end

def f() =
  test.equal(video_alpha((noise() : source(video=yuv420p(alpha=true)))), true)
  test.equal(video_alpha((noise() : source(video=yuv420p(alpha=false)))), false)
  test.equal(video_alpha((noise() : source(video=yuv420p))), null)
  test.pass()
end

test.check(f)
