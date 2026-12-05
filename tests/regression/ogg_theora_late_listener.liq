%include "../test.liq"

# A reader joining a shared harbor mount of Ogg/Theora mid-link gets its burst
# from a key frame, not from the link's start: its first decoded image is a key
# frame after the stream's first image.

settings.frame.video.width := 64
settings.frame.video.height := 64

port = 18473

s = sine()
s = source.mux.video(video=video.fill(blank()), s)

output.harbor(
  port=port,
  burst=2000,
  mount="video.ogg",
  %ogg(%theora(keyframe_frequency = 10), %vorbis),
  s
)

def check() =
  capture = file.temp(cleanup=true, "ogg_theora_late_listener", ".ogg")
  ignore(
    process.run(
      "curl -s -m 4 -o #{process.quote(capture)} http://127.0.0.1:#{
        port
      }/video.ogg"
    )
  )

  images =
    string.split(
      separator="\n",
      string.trim(
        process.read(
          "ffprobe -v error -select_streams v -show_entries \
           frame=key_frame,pts_time -of csv=p=0 #{process.quote(capture)}"
        )
      )
    )

  first = string.split(separator=",", list.hd(default="", images))

  if
    list.length(images) < 2
  then
    test.fail(
      "#{list.length(images)} image(s) decoded from #{file.size(capture)} bytes"
    )
  elsif
    float_of_string(list.nth(default="0", first, 1)) == 0.
  then
    test.fail(
      "the reader started at the stream's start, not mid-link: #{first}"
    )
  elsif
    list.nth(default="", first, 0) != "1"
  then
    test.fail(
      "first image is not a key frame: #{first}"
    )
  else
    test.pass()
  end
end

thread.run(delay=5., check)
