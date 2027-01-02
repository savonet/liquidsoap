%include "../test.liq"

# A cover larger than a FLAC block can hold is dropped, and the other tags are
# written.

# 40 MiB, that are also valid base64.
def rec double(s, n) =
  n == 0 ? s : double(s ^ s, n - 1)
end
oversized = double("xxxxxxxxxxxxxxxxxxxx", 21)

# A PNG picture, as far as its first bytes say.
oversized_cover = "iVBORw0KGgoAAAAA" ^ oversized

def title(filename) =
  string.trim(
    process.read(
      "ffprobe -v error -show_entries format_tags=title:stream_tags=title -of \
       csv=p=0 #{process.quote(filename)}"
    )
  )
end

pending = ref([])

def check(name, format, tag) =
  pending := name::pending()

  def on_close(filename) =
    title = title(filename)
    if
      not string.contains(substring="kept", title)
    then
      test.fail(
        "#{name}: the title is #{string.quote(title)}"
      )
    end
    left =
      atomic(
        fun () ->
          begin
            pending := list.remove(name, pending())
            pending()
          end
      )
    if left == [] then test.pass() end
  end

  s =
    metadata.map(
      insert_missing=true,
      fun (_) -> [("title", "kept"), tag],
      once(sine(duration=0.5))
    )
  clock.assign_new(sync="none", [s])
  output.file(
    fallible=true,
    on_close=on_close,
    format,
    file.temp(cleanup=true, "oversized_tags", ".out"),
    s
  )
end

%ifencoder %flac
check(
  "flac cover",
  %flac,
  ("coverart", oversized_cover)
)
%endif

if pending() == [] then test.skip() end
