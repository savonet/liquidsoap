%include "../test.liq"

# `bytes_per_page` sets the size of data pages.

pending = ref(2)

def done() =
  pending := pending() - 1
  if pending() == 0 then test.pass() end
end

def pages(path) =
  list.length(string.split(separator="OggS", file.contents(path))) - 1
end

def run(name, format, check) =
  s = once(sine(duration=2.))
  s = source.mux.video(video=video.fill(blank()), s)
  clock.assign_new(sync="none", [s])

  def on_close(path) =
    if check(path) then done() else test.fail() end
  end

  output.file(
    fallible=true,
    on_close=on_close,
    format,
    file.temp(cleanup=true, "ogg_pages_#{name}", ".ogg"),
    source.drop.video(s)
  )
end

default_pages = ref(null)
small_pages = ref(null)

def compare() =
  if
    null.defined(default_pages()) and null.defined(small_pages())
  then
    d = null.get(default_pages())
    n = null.get(small_pages())
    print(
      "pages: #{d} by default, #{n} with bytes_per_page=500"
    )
    n >= 2 * d
  else
    true
  end
end

def record(r, path) =
  r := pages(path)
  compare()
end

run("default", %ogg(%vorbis), fun (path) -> record(default_pages, path))
run(
  "small",
  %ogg(%vorbis(bytes_per_page = 500)),
  fun (path) -> record(small_pages, path)
)
