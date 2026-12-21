%include "../test.liq"

# What a script asks of a source between two cycles must not open a cycle on
# the sources below. The predicate of a source is evaluated only by a cycle.

evaluated = ref(0)

def available() =
  evaluated := evaluated() + 1
  true
end

def child() =
  s = sine(duration=60.)
  switch([(available, s.{track_sensitive = false})])
end

muxed = metadata.map(fun (m) -> m, child())
added = add([child(), child()])
let {metadata = m} = source.tracks(child())
merged =
  source(
    source.tracks(sine(duration=60.)).{metadata = track.metadata.merge([m])}
  )

# Kept awake by the fallback, which never reads it.
unread = sine(duration=60.)
main = fallback([sine(), unread])

clock.assign_new(sync="passive", [muxed, added, merged, main])
c = clock(muxed.clock)
list.iter(
  fun (s) -> ignore(output.dummy(fallible=true, s)),
  [muxed, added, merged, (main : source)]
)

def check_opens_nothing(name, ask) =
  before = evaluated()
  ask()
  if
    evaluated() != before
  then
    test.fail(
      "#{name} opened a cycle"
    )
  end
end

def check_source(named) =
  let (name, s) = named
  s = source.methods(s)
  check_opens_nothing(
    "#{name}.remaining()",
    fun () ->
      begin
        r = s.remaining()
        if
          r < 50. or 60. < r
        then
          test.fail(
            "#{name}: wrong remaining time: #{r}"
          )
        end
      end
  )
  check_opens_nothing(
    "#{name}.is_ready()",
    fun () ->
      if
        not s.is_ready()
      then
        test.fail(
          "#{name} is not ready"
        )
      end
  )
  check_opens_nothing("#{name}.self_sync()", {ignore(s.self_sync())})
  check_opens_nothing(
    "source.effective(#{name})",
    {ignore(source.effective(s))}
  )
  check_opens_nothing("#{name}.generate_frame()", {s.generate_frame()})
end

def check() =
  c.start()
  for _ = 1 to 5 do c.tick()  end
  if
    evaluated() == 0
  then
    test.fail(
      "no cycle evaluated the predicate"
    )
  end

  list.iter(
    check_source,
    [
      ("muxed", (muxed : source)),
      ("added", (added : source)),
      ("merged", (merged : source))
    ]
  )

  ignore(unread.is_ready())
  c.tick()
  if
    not unread.is_ready()
  then
    test.fail(
      "a source nobody reads is not probed when asked for"
    )
  end

  before = evaluated()
  c.tick()
  if
    evaluated() == before
  then
    test.fail(
      "no cycle after the reads"
    )
  end
  test.pass()
end

test.check(check)
