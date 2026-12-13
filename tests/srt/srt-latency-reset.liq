# After a latency reset the output is started and connecting again, in both
# roles: the peers receive data again (spec/output.md §3).
%include "../test.liq"
%include "helpers.inc"

settings.clock.max_latency := 0.5
s = sine()
caller_output =
  output.srt(host="127.0.0.1", port=19566, polling_delay=0.2, %wav, s)
listener_output = output.srt(mode="listener", port=19568, %wav, s)
i = input.srt(port=19566)
connections = ref(0)
i.on_connect(synchronous=true, fun () -> connections := connections() + 1)
output.dummy(fallible=true, i)
block = ref(false)
caller_output.on_output(
  synchronous=true,
  fun () ->
    if
      block()
    then
      block := false
      thread.pause(1.5)
    end
)

# A latency reset restarts the listener output, which rejects a peer connecting
# meanwhile: the peer exits with code 2 and connects again.
def receive_from_listener(args) =
  deadline = time() + 15.
  def rec attempt() =
    code =
      run_peer(
        "receive --port 19568 #{args}"
      )
    if
      code == 2 and time() < deadline and not test.done()
    then
      attempt()
    else
      code
    end
  end
  attempt()
end

def run() =
  thread.run(
    fun () ->
      ignore(
        receive_from_listener(
          "--duration 30"
        )
      )
  )
  wait_until(
    what="both peers",
    {connections() >= 1 and listener_output.sockets() != []}
  )

  # A slow startup can trip a latency reset of its own and reconnect early.
  connections_before_reset = connections()
  block := true
  wait_until(
    what="the caller output's reconnection",
    {connections() > connections_before_reset}
  )
  wait_until(
    what="data after the reset",
    {i.is_ready()}
  )
  if
    not caller_output.is_started()
  then
    test.fail(
      "caller output stopped after the reset"
    )
  end
  code =
    receive_from_listener(
      "--sizes after-reset.txt --duration 2"
    )
  if
    code != 0
  then
    test.fail(
      "listener output not listening after the reset"
    )
  end
  if
    payload_sizes("after-reset.txt") == []
  then
    test.fail(
      "no data from the listener output after the reset"
    )
  end
  test.pass()
end

thread.run(delay=0.1, run)
