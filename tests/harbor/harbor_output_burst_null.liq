%include "../test.liq"

# A listener of a shared harbor mount with no burst starts at the next access
# point, not at the end of the buffer: its first video packet is a key frame.

settings.frame.video.width := 160
settings.frame.video.height := 128

port = 18478

# Noise fills several pages per key-frame interval, so that the end of the
# buffer is rarely a key frame.
s = noise()

output.harbor(
  port=port,
  burst=null,
  mount="video.ogg",
  %ogg(%theora(keyframe_frequency = 25), %vorbis),
  s
)

def check() =
  capture = file.temp(cleanup=true, "harbor_output_burst_null", ".ogg")
  ignore(
    process.run(
      "curl -s -m 4 -o #{process.quote(capture)} http://127.0.0.1:#{
        port
      }/video.ogg"
    )
  )

  flags =
    string.split(
      separator="\n",
      string.trim(
        process.read(
          "ffprobe -v error -select_streams v -show_entries packet=flags -of \
           csv=p=0 #{process.quote(capture)}"
        )
      )
    )

  if
    list.length(flags) < 2
  then
    test.fail(
      "#{list.length(flags)} video packet(s) from #{file.size(capture)} bytes"
    )
  elsif
    not string.contains(prefix="K", list.hd(flags))
  then
    test.fail(
      "first video packet is not a key frame: #{list.hd(flags)}"
    )
  else
    test.pass()
  end
end

thread.run(delay=3., check)
