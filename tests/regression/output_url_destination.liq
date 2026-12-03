%include "../test.liq"

# output.url gets the options a live destination decides: MP4 is fragmented,
# so that a socket can carry it, and mp3 starts with no ID3v2 tag.

pending = ref(2)

def done() =
  pending := pending() - 1
  if pending() == 0 then test.pass() end
end

def probe(port, entries) =
  process.read(
    timeout=15.,
    "ffprobe -v error -show_entries #{entries} -of csv=p=0 tcp://127.0.0.1:#{
      port
    }?listen=1"
  )
end

def send(port, encoding) =
  output.url(restart_delay=0.2, url="tcp://127.0.0.1:#{port}", encoding, sine())
end

def check_mp4() =
  formats = string.trim(probe(18475, "format=format_name"))
  if
    string.contains(substring="mp4", formats)
  then
    done()
  else
    test.fail(
      "mp4 over a socket not read: #{string.quote(formats)}"
    )
  end
end

def check_mp3() =
  tags = string.trim(probe(18476, "format=format_name:format_tags"))
  if
    tags == "mp3"
  then
    done()
  else
    test.fail(
      "mp3 over a socket: #{string.quote(tags)}"
    )
  end
end

thread.run(check_mp4)
thread.run(check_mp3)
send(18475, %ffmpeg(format = "mp4", %audio(codec = "aac")))
send(18476, %ffmpeg(format = "mp3", %audio(codec = "libmp3lame")))
