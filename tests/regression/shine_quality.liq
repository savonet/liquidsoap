%include "../test.liq"

# %shine(quality=0) runs no psychoacoustic model, with its own encoder delay:
# the file still decodes to its input's length.

%ifencoder %shine
s = once(sine(duration=0.5))
clock.assign_new(sync="none", [s])

def on_close(filename) =
  decoded =
    int_of_string(
      default=0,
      string.trim(
        process.read(
          "ffmpeg -v quiet -i #{process.quote(filename)} -f s16le - | wc -c"
        )
      )
    )
  if
    decoded == 88200
  then
    test.pass()
  else
    test.fail(
      "#{decoded} bytes decoded, expected 88200"
    )
  end
end

output.file(
  fallible=true,
  on_close=on_close,
  %shine(quality = 0),
  file.temp(cleanup=true, "shine_quality", ".mp3"),
  s
)
%else
test.skip()
%endif
