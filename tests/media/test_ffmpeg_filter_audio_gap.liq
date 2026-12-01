%include "../test.liq"

# A pass-through filter graph keeps a gap in the input audio timestamps (#5751).
#
# A white flash and a beep start together every 2 s; audio packets between 4.5 and
# 5 s are dropped, so the decoded audio has a gap and the video does not.
settings.frame.video.width := 320
settings.frame.video.height := 240
settings.frame.video.framerate := 30

dir = file.temp_dir(cleanup=true, "filter-audio-gap")
input_file = "#{dir}/input.ts"
output_file = "#{dir}/output.ts"

def run_ffmpeg(args) =
  process.read(
    "ffmpeg -hide_banner -nostats #{args} 2>&1"
  )
end

ignore(
  run_ffmpeg(
    "-loglevel error -y -f lavfi -i \
     \"color=c=black:size=320x240:rate=30,drawbox=c=white:t=fill:enable='lt(mod(t\\,2)\\,0.03)'\" \
     -f lavfi -i \
     \"aevalsrc='0.8*sin(2*PI*1000*t)*lt(mod(t\\,2)\\,0.05)':s=48000:c=stereo\" \
     -t 10 -c:v libx264 -preset ultrafast -g 30 -pix_fmt yuv420p -c:a aac -bsf:a \
     \"noise=drop='between(pts*tb\\,4.5\\,5)'\" -f mpegts #{input_file}"
  )
)

# Largest step, in seconds, between consecutive audio packet timestamps.
def largest_audio_step(file) =
  lines =
    string.split(
      separator="\n",
      run_ffmpeg(
        "-i #{file} -map 0:a -c copy -f framecrc -"
      )
    )
  def numbers(pattern) =
    list.filter_map(
      fun (line) ->
        begin
          m = pattern.exec(line)
          m == [] ? null : float_of_string(m[1])
        end,
      lines
    )
  end
  time_base = numbers(r/^#tb 0: 1\/(\d+)/)
  previous = ref(-1.)
  largest = ref(0.)
  list.iter(
    fun (pts) ->
      begin
        if previous() >= 0. then largest := max(largest(), pts - previous()) end
        previous := pts
      end,
    numbers(r/^0, +(\d+),/)
  )
  time_base == [] ? 0. : largest() / list.hd(time_base)
end

input_step = largest_audio_step(input_file)
if
  input_step < 0.4
then
  test.fail(
    "input audio has no timestamp gap: largest step #{input_step} s"
  )
end

s = once(single(input_file))

def mk(graph) =
  tracks = source.tracks(s)
  v = ffmpeg.filter.video.input(graph, tracks.video)
  a = ffmpeg.filter.audio.input(graph, tracks.audio)
  {
    audio = ffmpeg.filter.audio.output(graph, a),
    video = ffmpeg.filter.video.output(graph, v)
  }
end

o =
  output.file(
    fallible=true,
    %ffmpeg(
      format = "mpegts",
      %audio.raw(codec = "aac"),
      %video.raw(codec = "libx264", preset = "ultrafast", g = 30)
    ),
    output_file,
    source(ffmpeg.filter.create(mk))
  )

# Seconds at which each line of an ffmpeg detection filter matches.
def times(pattern, args) =
  lines =
    string.split(
      separator="\n",
      run_ffmpeg(
        "-copyts -i #{output_file} #{args}"
      )
    )
  list.filter_map(
    fun (line) ->
      begin
        m = pattern.exec(line)
        m == [] ? null : float_of_string(m[1])
      end,
    lines
  )
end

def check() =
  flashes =
    times(
      r/black_end:([\d.]+)/,
      "-an -vf blackdetect=d=0.01:pix_th=0.5 -f null -"
    )
  beeps =
    times(
      r/silence_end: ([\d.]+)/,
      "-vn -af silencedetect=n=-30dB:d=0.01 -f null -"
    )
  def offset(flash) =
    nearest =
      list.fold(
        fun (best, beep) -> abs(beep - flash) < abs(best - flash) ? beep : best,
        infinity,
        beeps
      )
    nearest - flash
  end

  # The end of the file also ends a black stretch.
  offsets = list.map(offset, list.prefix(list.length(flashes) - 1, flashes))
  print(
    "Offsets: #{offsets}"
  )
  if
    list.length(offsets) < 4
  then
    test.fail(
      "measured #{list.length(offsets)} flashes, expected at least 4"
    )
  elsif
    list.exists(fun (d) -> abs(d) > 0.012, offsets)
  then
    test.fail(
      "audio and video out of sync after the gap: #{offsets}"
    )
  else
    test.pass()
  end
end

o.on_stop(synchronous=false, check)

c = clock.create(sync="none")
c.unify(o.clock)
