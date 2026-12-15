%include "../test.liq"

# A 64 MiB request body is read well within the default 10 s body timeout.
port = 18151
body_length = 64 * 1024 * 1024

def f() =
  received = ref(-1)
  harbor.http.register(
    port=port,
    method="POST",
    "/upload",
    fun (request, response) ->
      begin
        received := string.length(encoding="ascii", request.body())
        response.data("ok")
      end
  )

  ignore(
    http.post(
      timeout=60.,
      data=string.make(char_code=65, body_length),
      "http://127.0.0.1:#{port}/upload"
    )
  )

  if
    received() != body_length
  then
    test.fail(
      "received #{received()} bytes, expected #{body_length}"
    )
  end

  test.pass()
end

test.check(f)
