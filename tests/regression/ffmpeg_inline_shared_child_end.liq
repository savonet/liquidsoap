%include "../test.liq"

# The audio and video encoders share a child clock: the audio one can take the
# child down after the video one ended its track, leaving it nothing to serve.
settings.frame.video.framerate := 10
settings.frame.video.width := 64
settings.frame.video.height := 48

v =
  once(
    input.ffmpeg(
      self_sync=false,
      format="lavfi",
      "testsrc=size=64x48:rate=10:duration=1"
    )
  )

s = source.mux.audio(audio=sine(), v)
s = ffmpeg.raw.encode.audio_video(%ffmpeg(%audio.raw, %video.raw), s)

clock.assign_new(sync="none", [s])

o = output.dummy(fallible=true, s)
o.on_stop(synchronous=true, test.pass)
