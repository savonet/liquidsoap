%include "../test.liq"

# A "coverart" metadata is a cover: native %flac writes it as a picture only,
# and an output that does not export covers does not write it at all.

# A 1x1 PNG.
cover =
  "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNkYPhfDwAChwGA60e6kgAAAABJRU5ErkJggg=="

pending = ref([])

def check(name, ~export_cover_metadata, format) =
  pending := name::pending()

  def on_close(filename) =
    tags =
      process.read(
        "ffprobe -v error -show_entries format_tags:stream_tags #{
          process.quote(filename)
        }"
      )
    if
      not string.contains(substring="kept", tags)
    then
      test.fail(
        "#{name}: no title in #{tags}"
      )
    end
    if
      string.contains(substring=cover, tags)
    then
      test.fail(
        "#{name}: the cover is a tag in #{tags}"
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
      fun (_) -> [("title", "kept"), ("coverart", cover)],
      once(sine(duration=0.5))
    )
  clock.assign_new(sync="none", [s])
  output.file(
    fallible=true,
    export_cover_metadata=export_cover_metadata,
    on_close=on_close,
    format,
    file.temp(cleanup=true, "coverart_tag", ".out"),
    s
  )
end

%ifencoder %vorbis
check(
  "vorbis, no cover exported",
  export_cover_metadata=false,
  %vorbis
)
%endif
%ifencoder %flac
check(
  "flac file",
  export_cover_metadata=true,
  %flac
)
%endif

if pending() == [] then test.skip() end
