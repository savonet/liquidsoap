%include "../test.liq"

settings.icecast.prefer_address := "ipv4"

port = 1461
other_port = 1462

transport = http.transport.ssl(certificate="./ssl.cert", key="./ssl.key")
other_transport =
  http.transport.ssl(certificate="./ssl_other.cert", key="./ssl_other.key")

accepted = ref(false)
ip_rejected = ref(false)
dns_rejected = ref(false)

def check_done() =
  if accepted() and ip_rejected() and dns_rejected() then test.pass() end
end

def icecast_output(~address, ~port, ~transport, mount) =
  output.icecast(
    host=address,
    port=port,
    mount=mount,
    connection_timeout=1.,
    timeout=1.,
    transport=transport,
    %vorbis,
    sine()
  )
end

def expect_rejected(name, rejected, s) =
  s.on_connect(
    synchronous=true,
    fun () ->
      test.fail(
        "#{name}: connected to a server whose certificate does not match"
      )
  )

  s.on_error(
    synchronous=true,
    fun (~restart_in, err) ->
      if
        string.contains(substring="mismatch", error.methods(err).message)
      then
        restart_in(null)
        rejected := true
        check_done()
      else
        print(
          "#{name}: retrying after: #{error.methods(err).message}"
        )
        restart_in(0.5)
      end
  )
end

def start_outputs() =
  ok =
    icecast_output(
      address="localhost",
      port=port,
      transport=transport,
      "ssl_host"
    )
  ok.on_connect(
    synchronous=true,
    fun () ->
      begin
        accepted := true
        check_done()
      end
  )

  expect_rejected(
    "IP address",
    ip_rejected,
    icecast_output(
      address="127.0.0.1",
      port=port,
      transport=transport,
      "ssl_ip"
    )
  )

  expect_rejected(
    "Hostname",
    dns_rejected,
    icecast_output(
      address="localhost",
      port=other_port,
      transport=other_transport,
      "ssl_other"
    )
  )
end

i = input.harbor(buffer=2., port=port, transport=transport, "ssl_host")
output.dummy(fallible=true, i)

other =
  input.harbor(
    buffer=2.,
    port=other_port,
    transport=other_transport,
    "ssl_other"
  )
output.dummy(fallible=true, other)

i.on_wake_up(synchronous=false, start_outputs)
