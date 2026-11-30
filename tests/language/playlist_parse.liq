%include "../test.liq"

def f() =
  tmpdir = file.temp_dir("playlist_parse")
  on_cleanup({file.rmdir(tmpdir)})

  def parse(name, content) =
    fname = path.concat(tmpdir, name)
    file.write(data=content, fname)
    playlist.parse(fname)
  end

  m3u = "#EXTM3U\nhttp://host/a.mp3\nhttp://host/b.mp3\n"

  entries = list.map(snd, parse("valid", m3u))
  if
    entries != ["http://host/a.mp3", "http://host/b.mp3"]
  then
    test.fail(
      "valid m3u: #{entries}"
    )
  end

  binary = parse("binary", "#{m3u}\x00\x01\x02")
  if
    binary != []
  then
    test.fail(
      "binary content parsed as: #{binary}"
    )
  end

  settings.playlist.max_size := 10
  too_large = parse("too_large", m3u)
  settings.playlist.max_size := 16 * 1024 * 1024
  if
    too_large != []
  then
    test.fail(
      "file over max_size parsed as: #{too_large}"
    )
  end

  test.pass()
end

test.check(f)
