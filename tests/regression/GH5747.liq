%include "../test.liq"

# A script catching a source's failure to wake up gets the same failure on its
# next attempt, and a working source once the cause is gone.
blocker = socket.unix()
blocker.bind(
  socket.address.internet_address(socket.internet_address.any, 47140)
)
blocker.listen(5)

next = ref(null)
d =
  source.dynamic(
    fun () ->
      begin
        s = next()
        next := null
        s
      end
  )

output.dummy(fallible=true, d)
h = input.harbor("/live", port=47140)

def prepare() =
  try
    next := d.prepare(h)
    true
  catch _ do
    false
  end
end

def run() =
  if
    prepare()
  then
    test.fail(
      "input.harbor prepared with its port taken"
    )
  elsif
    prepare()
  then
    test.fail(
      "input.harbor prepared with its port taken, after a failed attempt"
    )
  elsif
    source.is_up(h)
  then
    test.fail(
      "input.harbor up after failing to bind"
    )
  else
    blocker.close()
    if
      not prepare()
    then
      test.fail(
        "input.harbor failed to prepare with its port free"
      )
    elsif
      not source.is_up(h)
    then
      test.fail(
        "input.harbor prepared but not up"
      )
    else
      test.pass()
    end
  end
end

thread.run(delay=0.1, run)
