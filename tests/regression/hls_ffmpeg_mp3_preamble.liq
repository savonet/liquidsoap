%include "../test.liq"

# HLS mp3 segments from %ffmpeg carry the output's own ID3 tags only: the mp3
# muxer writes no ID3v2 tag of its own.

dir = file.temp_dir("hls_ffmpeg_mp3_preamble")
on_cleanup({file.rmdir(dir)})

s = once(sine(duration=5.))
clock.assign_new(sync="none", [s])

segments = ref(0)

def on_stop() =
  if
    segments() == 0
  then
    test.fail(
      "no segment written"
    )
  else
    test.pass()
  end
end

o =
  output.file.hls(
    fallible=true,
    segment_duration=2.,
    dir,
    [("a", %ffmpeg(format = "mp3", %audio(codec = "libmp3lame")))],
    s
  )

def check(change) =
  if
    change.state == "created" and string.contains(suffix=".mp3", change.path)
  then
    segments := segments() + 1
    if
      string.contains(
        encoding="ascii",
        substring="Lavf",
        file.contents(change.path)
      )
    then
      test.fail(
        "#{change.path} carries the muxer's ID3v2 tag"
      )
    end
  end
end

ignore(o.on_file_change(synchronous=true, check))
ignore(o.on_stop(synchronous=true, on_stop))
