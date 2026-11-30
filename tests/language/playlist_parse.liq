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

  wrong_extension = parse("wrong.pls", m3u)
  if
    wrong_extension != []
  then
    test.fail(
      "M3U content behind a .pls extension parsed as: #{wrong_extension}"
    )
  end

  pls_as_m3u =
    list.map(
      snd,
      parse("station.m3u", "[playlist]\nFile1=http://host/stream\nTitle1=Foo\n")
    )
  if
    pls_as_m3u != []
  then
    test.fail(
      "PLS content behind a .m3u extension parsed as: #{pls_as_m3u}"
    )
  end

  colon_prose =
    parse(
      "colon.txt",
      "Hello\nNote: remember this\n"
    )
  if
    colon_prose != []
  then
    test.fail(
      "text with a word and a colon parsed as: #{colon_prose}"
    )
  end

  with_header = list.map(snd, parse("radio.txt", "#EXTM3U\nmusic/foo.mp3\n"))
  if
    with_header != ["music/foo.mp3"]
  then
    test.fail(
      "#EXTM3U header not enough to detect M3U: #{with_header}"
    )
  end

  cue_with_bom =
    parse(
      "album.txt",
      "\xEF\xBB\xBFFILE \"track.mp3\" WAVE\n  TRACK 01 AUDIO\n    INDEX 01 \
       00:00:00\n"
    )
  if
    list.length(cue_with_bom) != 1
  then
    test.fail(
      "cue sheet starting with a UTF-8 BOM: #{cue_with_bom}"
    )
  end

  fifo = path.concat(tmpdir, "fifo")
  ignore(
    process.run(
      "mkfifo #{process.quote(fifo)}"
    )
  )

  # The shell opens the pipe write-only, so the writer waits for the reader.
  thread.run(
    {
      ignore(
        process.run(
          "printf '%s' #{process.quote(m3u)} > #{process.quote(fifo)}"
        )
      )
    }
  )
  from_pipe = list.map(snd, playlist.parse(fifo))
  if
    from_pipe != ["http://host/a.mp3", "http://host/b.mp3"]
  then
    test.fail(
      "playlist read from a pipe: #{from_pipe}"
    )
  end

  test.pass()
end

test.check(f)
