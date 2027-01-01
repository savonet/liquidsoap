%include "../test.liq"

# The printed form of an Ogg format is a format, with the same parameters.

def check(format, parameters) =
  def print_format(format) =
    let eval value = format
    string(value)
  end
  printed = print_format(format)
  list.iter(
    fun (parameter) ->
      if
        not string.contains(substring=parameter, printed)
      then
        test.fail(
          "#{format}: no #{parameter} in #{printed}"
        )
      end,
    parameters
  )
  printed_again = print_format(printed)
  if
    printed_again != printed
  then
    test.fail(
      "#{printed} gives #{printed_again}"
    )
  end
end

def f() =
%ifencoder %opus
  check("%opus(bitrate=1)", ["bitrate=1,"])
  check("%opus(bitrate=512)", ["bitrate=512,"])
  check(
    "%opus(bitrate=96, bytes_per_page=500, vbr=\"none\")",
    ["bitrate=96,", "bytes_per_page=500", "vbr=\"none\""]
  )
  check(
    "%opus(bitrate=\"auto\", complexity=5)",
    ["bitrate=\"auto\"", "complexity=5"]
  )
%endif
%ifencoder %vorbis
  check(
    "%vorbis(quality=0.5, bytes_per_page=500)",
    ["bytes_per_page=500"]
  )
  check("%vorbis.cbr(bitrate=96)", ["bitrate=96"])
%endif
  test.pass()
end

test.check(f)
