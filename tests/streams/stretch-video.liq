%include "../test.liq"

# `stretch` keeps all tracks in sync: a white second with a tone in each PCM
# format, then a black and silent one, must change length together.

# Several images in each frame, so that their positions matter.
settings.frame.duration := 0.4
settings.frame.video.width := 160
settings.frame.video.height := 120
settings.frame.video.framerate := 10

# One value for each image, or each tenth of a second of audio.
def measure(graph, key) =
  lines =
    process.read.lines(
      "ffprobe -v error -f lavfi #{process.quote(graph)} -show_entries \
       frame_tags=lavfi.#{key} -of default=nw=1:nk=1"
    )
  lines = list.filter(fun (l) -> l != "", lines)
  list.map(fun (l) -> float_of_string(l), lines)
end

ratios = [1., 1.5, 0.5]
pending = ref(list.length(ratios))
test_clock = clock.create(sync="none")

def check((ratio:float)) =
  picture = video.fill(color=0xffffff, blank(duration=1.))
  tone = source.tracks(sine(duration=1., 440.)).audio
  first =
    source(
      {
        audio = tone,
        audio_2 = tone,
        audio_3 = track.encode.audio.pcm_s16(tone),
        audio_4 = track.encode.audio.pcm_f32(tone),
        video = source.tracks(picture).video
      }
    )
  s = sequence(merge=true, [once(first), once(blank(duration=1.))])
  s = stretch(ratio=ratio, s)
  test_clock.unify(s.clock)

  def on_close(filename) =
    images = measure("movie=#{filename},signalstats", "signalstats.YAVG")
    def loud(stream) =
      levels =
        measure(
          "amovie=#{filename}:si=#{
            stream
          },asetnsamples=4410,astats=metadata=1:reset=1",
          "astats.Overall.RMS_level"
        )
      list.map(fun (l) -> l > -30., levels)
    end
    n = int(10. * ratio)
    expected = list.init(2 * n, fun (i) -> i < n)
    white = list.map(fun (y) -> y > 200., images)
    test.equal(
      (ratio, white, list.map(loud, [0, 1, 2, 3])),
      (ratio, expected, list.init(4, fun (_) -> expected))
    )
    pending := pending() - 1
    if pending() == 0 then test.pass() end
  end

  output.file(
    fallible=true,
    on_close=on_close,
    %ffmpeg(
      format = "mkv",
      %audio(codec = "pcm_s16le"),
      %audio_2(codec = "pcm_s16le"),
      %audio_3(pcm_s16, codec = "pcm_s16le"),
      %audio_4(pcm_f32, codec = "pcm_s16le"),
      %video(codec = "libx264", preset = "ultrafast", crf = 0)
    ),
    file.temp(cleanup=true, "stretch-video", ".mkv"),
    s
  )
end

list.iter(check, ratios)
