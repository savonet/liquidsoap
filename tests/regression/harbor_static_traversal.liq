%include "../test.liq"

port = 8471

root = file.temp_dir(cleanup=true, "harbor_static", "")
served = path.concat(root, "served")
file.mkdir(served)
file.mkdir(path.concat(served, "sub"))
file.write(data="public", path.concat(served, "hello.txt"))
file.write(data="secret", path.concat(root, "secret.txt"))

harbor.http.static(port=port, path="/", served)

# curl's --path-as-is sends literal ".." segments unchanged.
def fetch(request_path) =
  process.read(
    "curl -s --path-as-is -m 5 -w ' %{http_code}' " ^
      process.quote("http://127.0.0.1:#{port}#{request_path}")
  )
end

def expect(request_path, expected) =
  response = fetch(request_path)
  if
    response != expected
  then
    test.fail(
      "#{request_path}: expected #{string.quote(expected)}, got #{
        string.quote(response)
      }"
    )
  end
end

def check() =
  expect(
    "/hello.txt",
    "public 200"
  )
  expect(
    "/../secret.txt",
    " 404"
  )
  expect(
    "/%2e%2e/secret.txt",
    " 404"
  )
  expect(
    "/sub/%2e%2e/%2e%2e/secret.txt",
    " 404"
  )
  expect(
    "/sub/..%2f..%2fsecret.txt",
    " 404"
  )
  expect(
    "/..%5csecret.txt",
    " 404"
  )
  expect(
    "/sub/../hello.txt",
    " 404"
  )
  test.pass()
end

test.check(check)
