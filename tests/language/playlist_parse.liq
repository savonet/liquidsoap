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

  prose =
    parse(
      "notes.txt",
      "Hello world\nthis is not a playlist\n"
    )
  if
    prose != []
  then
    test.fail(
      "plain text parsed as: #{prose}"
    )
  end

  track = path.concat(tmpdir, "track.mp3")
  file.write(data="", track)
  headerless = list.map(snd, parse("list.txt", "track.mp3\n"))
  if
    headerless != [track]
  then
    test.fail(
      "headerless list of existing files: #{headerless}"
    )
  end

  by_extension = list.map(snd, parse("missing.m3u", "missing.mp3\n"))
  if
    by_extension != ["missing.mp3"]
  then
    test.fail(
      ".m3u extension not used for detection: #{by_extension}"
    )
  end

  wrong_extension = list.map(snd, parse("wrong.pls", m3u))
  if
    wrong_extension != ["http://host/a.mp3", "http://host/b.mp3"]
  then
    test.fail(
      "no fallback to autodetection after a wrong extension: #{wrong_extension}"
    )
  end

  test.pass()
end

test.check(f)
