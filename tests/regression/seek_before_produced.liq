%include "../test.liq"

# The child's callback runs while its parent is producing: the seek waits for
# the parent to finish, parked, while the cycle goes on.
child = sine(duration=10.)
parent = amplify(1., child)
seeked = ref(null)

def on_track(_) =
  if
    null.defined(seeked())
  then
    ()
  else
    seeked := parent.seek(2.)
    s = null.get(seeked())
    if
      s == 2.
    then
      test.pass()
    else
      test.fail(
        "seek before the parent produced moved by #{s}"
      )
    end
  end
end

child.on_track(synchronous=true, on_track)

thread.run(
  delay=30.,
  fun () ->
    test.fail(
      "the seek waiting for its source to produce never ran"
    )
)

clock.assign_new(sync="none", [parent])
output.dummy(fallible=true, parent)
