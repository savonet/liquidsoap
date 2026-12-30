%include "../test.liq"

# All tracks of `stretch` must use the same ratio, also with a getter returning
# another value each time it is called. A white second with a tone, then a black
# and silent one, must change together.

settings.frame.video.width := 160
settings.frame.video.height := 120
settings.frame.video.framerate := 10

calls = ref(0)

def ratio() =
  ref.incr(calls)
  calls() mod 2 == 0 ? 0.5 : 1.5
end

picture = video.fill(color=0xffffff, blank(duration=1.))
first =
  source(
    {
      audio = source.tracks(sine(duration=1., 440.)).audio,
      video = source.tracks(picture).video
    }
  )
s = sequence(merge=true, [once(first), once(blank(duration=1.))])
s = stretch(ratio=ratio, s)

test_clock = clock.create(sync="none")
test_clock.unify(s.clock)

# How many tenths of a second are above a level.
def count_above(level, graph, key) =
  lines =
    process.read.lines(
      "ffprobe -v error -f lavfi #{process.quote(graph)} -show_entries \
       frame_tags=lavfi.#{key} -of default=nw=1:nk=1"
    )
  lines = list.filter(fun (l) -> l != "", lines)
  list.length(list.filter(fun (l) -> float_of_string(l) > level, lines))
end

def check(filename) =
  white = count_above(200., "movie=#{filename},signalstats", "signalstats.YAVG")
  loud =
    count_above(
      -30.,
      "amovie=#{filename},asetnsamples=4410,astats=metadata=1:reset=1",
      "astats.Overall.RMS_level"
    )
  if
    white == 0 or loud == 0 or abs(white - loud) > 1
  then
    test.fail(
      "#{white} white images for #{loud} tenths of a second of tone"
    )
  else
    test.pass()
  end
end

output.file(
  fallible=true,
  on_close=check,
  %ffmpeg(
    format = "mkv",
    %audio(codec = "pcm_s16le"),
    %video(codec = "libx264", preset = "ultrafast", crf = 0)
  ),
  file.temp(cleanup=true, "stretch-shared-ratio", ".mkv"),
  s
)
