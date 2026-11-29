%include "../test.liq"

# A pass-through filter graph keeps audio and video aligned (#5738).
#
# Each 4.01 s segment starts with video one AAC frame after audio and ends in the
# middle of a frame, then the input pauses, which ends a graph generation.
settings.frame.video.width := 320
settings.frame.video.height := 240
settings.frame.video.framerate := 30

dir = file.temp_dir(cleanup=true, "filter-reconnect-sync")
segment = "#{dir}/segment.ts"
output_file = "#{dir}/output.ts"

def run_ffmpeg(args) =
  process.read(
    "ffmpeg -hide_banner -nostats #{args} 2>&1"
  )
end

ignore(
  run_ffmpeg(
    "-loglevel error -y -f lavfi -i \
     \"color=c=black:size=320x240:rate=30,drawbox=c=white:t=fill:enable='lt(mod(t\\,3)\\,0.03)'\" \
     -f lavfi -i \
     \"aevalsrc='0.8*sin(2*PI*1000*t)*lt(mod(t\\,3)\\,0.05)':s=48000:c=stereo\" \
     -t 4.01 -c:v libx264 -preset ultrafast -g 30 -pix_fmt yuv420p -c:a aac -f \
     mpegts #{segment}"
  )
)

queue = request.queue()

def through_graph(s) =
  def mk(graph) =
    tracks = source.tracks(s)
    video = ffmpeg.filter.video.input(graph, tracks.video)
    audio = ffmpeg.filter.audio.input(graph, tracks.audio)
    {
      audio = ffmpeg.filter.audio.output(graph, audio),
      video = ffmpeg.filter.video.output(graph, video)
    }
  end
  source(ffmpeg.filter.create(mk))
end

graph =
  through_graph(
    (queue : source(audio=ffmpeg.audio.raw, video=ffmpeg.video.raw))
  )

s =
  fallback(
    [
      graph.{track_sensitive = {false}},
      ffmpeg.raw.encode.audio_video(
        %ffmpeg(%audio.raw(samplerate = 48000), %video.raw),
        blank()
      )
    ]
  )

o =
  output.file(
    %ffmpeg(
      format = "mpegts",
      %audio.raw(codec = "aac"),
      %video.raw(codec = "libx264", preset = "ultrafast", g = 30)
    ),
    output_file,
    s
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

  # The last flash can lose its beep to the end of the file.
  offsets = list.map(offset, list.prefix(list.length(flashes) - 1, flashes))
  print(
    "Offsets: #{offsets}"
  )
  if
    list.length(offsets) < 5
  then
    test.fail(
      "measured #{list.length(offsets)} flashes, expected at least 5"
    )
  elsif
    list.exists(fun (d) -> abs(d) > 0.012, offsets)
  then
    test.fail(
      "audio and video out of sync after the graph: #{offsets}"
    )
  else
    test.pass()
  end
end

o.on_stop(synchronous=false, check)

frames = ref(0)
ticker = blank()
ticker.on_frame(
  synchronous=true,
  fun () ->
    begin
      frames := frames() + 1
      if
        frames() mod 250 == 1 and frames() < 1500
      then
        queue.push.uri(segment)
      end
      if frames() == 1500 then o.stop() end
    end
)
output.dummy(ticker)

c = clock.create(sync="none")
c.unify(s.clock)
c.unify(ticker.clock)
