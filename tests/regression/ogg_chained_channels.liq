%include "../test.liq"

# A chained file plays to its end when its links have different numbers of
# channels.

%ifencoder %vorbis
def encode(format, on_done) =
  s = once(sine(duration=2.))
  clock.assign_new(sync="none", [s])
  output.file(
    fallible=true,
    on_close=on_done,
    format,
    file.temp(cleanup=true, "link", ".ogg"),
    s
  )
end

def play(links) =
  chained = file.temp(cleanup=true, "chained", ".ogg")
  list.iter(
    fun (link) -> file.write(data=file.contents(link), append=true, chained),
    links
  )
  s = once(single(chained))
  clock.assign_new(sync="none", [s])
  played = ref(0.)
  s.on_frame(synchronous=true, {played := s.time()})
  o = output.dummy(fallible=true, s)
  o.on_stop(
    synchronous=true,
    {
      if
        abs(played() - 6.) > 0.1
      then
        test.fail(
          "played #{played()}s of 6s"
        )
      else
        test.pass()
      end
    }
  )
end

encode(
  %vorbis(mono),
  fun (mono) ->
    encode(%vorbis(stereo), fun (stereo) -> play([mono, stereo, mono]))
)
%else
test.skip()
%endif
