%include "../test.liq"

port = 8471

root = file.temp_dir(cleanup=true, "harbor_static", "")
served = path.concat(root, "served")
file.mkdir(served)
file.mkdir(path.concat(served, "sub"))
file.write(data="public", path.concat(served, "hello.txt"))
file.write(data="secret", path.concat(root, "secret.txt"))

def symlink(target, name) =
  ignore(
    process.run(
      "ln -s #{process.quote(target)} #{
        process.quote(path.concat(served, name))
      }"
    )
  )
end

symlink("../secret.txt", "secret_link.txt")
symlink("..", "up")
symlink("hello.txt", "hello_link.txt")

harbor.http.static(port=port, path="/", served)

# curl's --path-as-is sends literal ".." segments unchanged.
def fetch(request_path) =
  process.read(
    "curl -s --path-as-is -m 5 -w ' %{http_code}' " ^
      process.quote("http://127.0.0.1:#{port}#{request_path}")
  )
end

def check() =
  def expect(case) =
    let (request_path, expected) = case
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

  list.iter(
    expect,
    [
      (
        "/hello.txt",
        "public 200"
      ),
      (
        "/../secret.txt",
        " 404"
      ),
      (
        "/%2e%2e/secret.txt",
        " 404"
      ),
      (
        "/sub/%2e%2e/%2e%2e/secret.txt",
        " 404"
      ),
      (
        "/sub/..%2f..%2fsecret.txt",
        " 404"
      ),
      (
        "/secret_link.txt",
        " 404"
      ),
      (
        "/up/secret.txt",
        " 404"
      ),
      (
        "/sub/../hello.txt",
        "public 200"
      ),
      (
        "/hello_link.txt",
        "public 200"
      ),
      (
        "/up/served/hello.txt",
        "public 200"
      )
    ]
  )
  test.pass()
end

test.check(check)
