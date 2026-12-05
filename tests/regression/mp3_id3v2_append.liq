%include "../test.liq"

# An explicit ID3v2 tag is written at the start of a stream only: a run
# appending to an existing file writes audio frames after it, with no tag.

prefix =
  "existing contents"
pending = ref(0)

def check(name, format) =
  pending := pending() + 1
  path = file.temp(cleanup=true, "mp3_id3v2_append_#{name}", ".mp3")
  file.write(data=prefix, path)
  s =
    metadata.map(
      insert_missing=true,
      fun (_) -> [("title", "foo")],
      once(sine(duration=0.5))
    )
  clock.assign_new(sync="none", [s])

  def on_close(filename) =
    contents = file.contents(filename)
    start = string.length(prefix)
    appended =
      string.sub(
        encoding="ascii",
        contents,
        start=start,
        length=string.length(contents) - start
      )
    print(
      "#{name}: #{string.length(appended)} bytes appended"
    )
    if
      string.sub(encoding="ascii", contents, start=0, length=start) == prefix
      and string.length(appended) > 1000
      and not string.contains(encoding="ascii", substring="ID3", appended)
      and not string.contains(encoding="ascii", substring="Xing", appended)
      and not string.contains(encoding="ascii", substring="Info", appended)
    then
      pending := pending() - 1
      if pending() == 0 then test.pass() end
    else
      test.fail()
    end
  end

  output.file(fallible=true, append=true, on_close=on_close, format, path, s)
end

check("lame", %mp3(id3v2 = true))
%ifencoder %ffmpeg
check(
  "ffmpeg",
  %ffmpeg(format = "mp3", id3v2_version = 3, %audio(codec = "libmp3lame"))
)
%endif
