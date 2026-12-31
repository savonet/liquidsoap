%include "../test.liq"

# Track marks taken from another source also decide where tracks end: `sequence`
# must not move on when the first tone is over.
tones = sequence([sine(duration=0.1), sine()])
marks = source.tracks(sine()).track_marks
s = source(source.tracks(tones).{track_marks = marks})
s = sequence([s, sine()])

s.on_position(
  synchronous=true,
  position=0.5,
  allow_partial=false,
  fun (_, _) ->
    begin
      test.equal(list.length(tones.queue()), 1)
      test.equal(list.length(s.queue()), 2)
      test.pass()
    end
)

output.dummy(s)
