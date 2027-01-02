%include "../test.liq"

# What %ogg cannot hold is refused, and so are the removed encoders.

%ifencoder %vorbis
%ifencoder %theora
test.fail(
  "%theora is available"
)
%endif

def accepted(format) =
  try
    let eval _ = format
    true
  catch _ do
    false
  end
end

def f() =
  def check(expected, format) =
    if
      accepted(format) != expected
    then
      test.fail(
        "#{format}: #{expected ? "refused" : "accepted"}"
      )
    end
  end

  list.iter(
    fun (format) -> check(true, format),
    [
      "%ogg(%vorbis)",
      "%vorbis(quality = -0.1)",
      "%vorbis(bytes_per_page = 1)"
    ]
  )
  list.iter(
    fun (format) -> check(false, format),
    [
      "%theora",
      "%speex",
      "%ogg(%theora, %vorbis)",
      "%ogg(%vorbis, %theora)",
      "%ogg(%vorbis, %vorbis)",
      "%ogg(%vorbis, %mp3)",
      "%ogg(%vorbis, foo = 1)",
      "%ogg(%mp3)",
      "%ogg()",
      "%vorbis(quality = -0.2)",
      "%vorbis(bytes_per_page = 0)",
      "%vorbis(bytes_per_page = 65026)",
      "%ogg(%flac(bytes_per_page = 500))",
      "%flac(bytes_per_page = 500)"
    ]
  )
  test.pass()
end

test.check(f)
%else
test.skip()
%endif
