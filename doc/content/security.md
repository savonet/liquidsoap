# Security model

A Liquidsoap script is a program: it runs commands, reads and writes files
and opens ports because you tell it to. Security is a contract with two
sides. Liquidsoap provides safe defaults, safe primitives and the security
properties it advertises. You do your due diligence: you choose whom you
trust, and you use the primitives you are given.

To report a vulnerability, see our [security
policy](https://github.com/savonet/liquidsoap/security/policy). Published
advisories are listed on the [security page](https://www.liquidsoap.info/security/).

## What Liquidsoap guarantees

Input from parties nobody vouched for, such as a client connecting to a
harbor port before it has authenticated, or a malformed file, never runs
code, never reaches files your script did not name, never gets past an
authentication check, and never stops anything but its own connection or
request.

Features that promise a security property are kept to that promise on every
implementation: harbor and `icecast.server` authentication, TLS certificate
verification, `harbor.http.static` confinement to its directory,
`process.quote`, SRT encryption, the process sandbox, and passwords kept out
of the logs unless `settings.harbor.verbose` is set. A broken promise is a
vulnerability, and we handle it as one.

## What you are responsible for

- **Your script is code.** `process.run`, `eval` and the template side of
  `%` run what you give them. The process sandbox (`settings.sandbox`)
  limits what an external process can reach, but it is a second line of
  defense: be careful about how your script lets others drive external
  processes.
- **Credentials.** Default passwords such as `hackme` are placeholders:
  change them, and send them only over encrypted transports. List them in
  `settings.log.secrets` to keep them out of every log line.
- **Network exposure.** Choose who can reach what your script opens. The
  telnet server has no authentication, and binding it to `127.0.0.1` is not
  one: anyone who can reach it can push requests, and requests can run
  commands.
- **Content sources.** Playlists, request queues, remote URLs and the
  metadata of your files can use any [protocol](protocols.md), including
  `process:`, which runs a command. Only feed your script content from
  sources you trust that far, and over HTTPS when it crosses a network you
  do not control.
- **Strings you build.** When you put a value in a command, a query, a path
  or a header, escape it for that language: `process.quote` for shell
  arguments (or no shell at all, with `process.run(args=...)`), `sqlite.escape` for SQL, `url.encode` for URLs,
  `string.escape.html` for HTML. String interpolation `"#{x}"` does not
  escape anything. Raw strings `{|...|}` keep a literal verbatim, with no
  interpolation, and do not escape values either.
- **The host.** Do not run Liquidsoap as root, and keep FFmpeg, OpenSSL and
  your other libraries up to date.

## For developers

The full model, how issues are rated and the list of security contracts are
in the [security specification](https://github.com/savonet/liquidsoap/blob/main/src/spec/security.md).
