%include "../test.liq"

# An Ogg file with video plays whether or not its video is wanted: the native
# decoder has audio only and must leave the video to FFmpeg. The file has an
# empty packet, which repeats the previous image.

%ifencoder %ffmpeg
pending = ref(2)

def check(name, s, o) =
  played = ref(0.)
  s.on_frame(synchronous=true, {played := s.time()})
  o.on_stop(
    synchronous=true,
    {
      if
        abs(played() - 2.) > 0.1
      then
        test.fail(
          "#{name}: played #{played()}s"
        )
      end
      pending := pending() - 1
      if pending() == 0 then test.pass() end
    }
  )
end

a = once(single("theora-test.ogv"))
check(
  "audio",
  a,
  output.file(fallible=true, %wav, file.temp(cleanup=true, "ogg", ".wav"), a)
)

v = once(single("theora-test.ogv"))
check(
  "video",
  v,
  output.file(
    fallible=true,
    %ffmpeg(
      format = "matroska",
      %audio(codec = "aac"),
      %video(codec = "rawvideo")
    ),
    file.temp(cleanup=true, "ogg", ".mkv"),
    v
  )
)
%else
test.skip()
%endif
