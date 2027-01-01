%include "../test.liq"

# A chained file plays to its end when its links change codec, sample rate and
# channel count, and %ogg(%flac) files carry their length.

settings.decoder.decoders := ["ogg"]

%ifencoder %opus
%ifencoder %vorbis
%ifencoder %flac
dir = file.temp_dir("ogg_chained_formats")
on_cleanup({file.rmdir(dir)})

def check() =
  flac = file.contents("#{dir}/flac.ogg")

  # The sample count of STREAMINFO ends 26 bytes after the start of "fLaC".
  start = string.index(substring="fLaC", flac)
  samples =
    string.binary.to_int(
      little_endian=false,
      string.sub(encoding="ascii", flac, start=start + 22, length=4)
    )
  if
    samples != 44100
  then
    test.fail(
      "STREAMINFO: #{samples} samples"
    )
  end

  chained = "#{dir}/chained.ogg"
  list.iter(
    fun (name) ->
      file.write(
        data=file.contents("#{dir}/#{name}.ogg"),
        append=true,
        chained
      ),
    ["opus", "vorbis", "flac"]
  )

  s = once(single(chained))
  titles = ref([])
  duration = ref(0.)
  s.on_frame(synchronous=true, {duration := s.time()})
  s.on_metadata(
    synchronous=true,
    fun (m) -> if m["title"] != "" then titles := [...titles(), m["title"]] end
  )
  clock.assign_new(sync="none", [s])
  o = output.dummy(fallible=true, s)
  o.on_stop(
    synchronous=true,
    {
      if
        titles() != ["opus", "vorbis", "flac"] or abs(duration() - 3.) > 0.05
      then
        test.fail(
          "titles: #{titles()}, duration: #{duration()}"
        )
      else
        test.pass()
      end
    }
  )
end

pending = ref(3)

def encode(name, format) =
  s =
    metadata.map(
      insert_missing=true,
      fun (_) -> [("title", name)],
      once(sine(duration=1.))
    )
  clock.assign_new(sync="none", [s])
  output.file(
    fallible=true,
    on_close=fun (_) ->
      begin
        left =
          atomic(
            {
              let _ = pending := pending() - 1
              pending()
            }
          )
        if left == 0 then check() end
      end,
    format,
    "#{dir}/#{name}.ogg",
    s
  )
end

encode("opus", %opus)
encode("vorbis", %vorbis(mono, samplerate = 22050))
encode("flac", %ogg(%flac(stereo)))
%else
test.skip()
%endif
%else
test.skip()
%endif
%else
test.skip()
%endif
