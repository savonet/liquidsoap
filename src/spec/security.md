# Security (Part A)

What Liquidsoap promises about input it does not trust, what it expects
from the script in return, how a security issue is rated and how it is
handled. This document owns the trust boundary, the user contracts, the
security contracts and their inventory, and the rating of security issues
for every part of Liquidsoap. It relies on [faults.md](faults.md) for what
a contained fault is, and on [testing.md](testing.md) for what a check is.

The guiding rule extends Liquidsoap's motto, "simple things should be
simple, complex things should be possible": simple things are secure by
default, and complex things are as secure as the script makes them. The
safe way to do a common task MUST be the simplest one, and the standard
library MUST use it. A less safe form stays available for what the safe
one cannot express, documented with the primitive that makes it safe.

Supported versions and the disclosure process are in
[SECURITY.md](../../SECURITY.md).

## 1. Trust boundary

Security is a contract with two sides. Liquidsoap provides safe defaults,
safe primitives and the security properties it advertises (§3). The script
author does their due diligence: they choose whom they trust and use the
primitives they are given (§2).

**Trusted:** the script, the settings, the command line, the environment
Liquidsoap is started with, and the files and commands the script names.
Liquidsoap does what they say, including running commands, reading and
writing files and opening ports.

**Vouched for:** the content sources the script chooses: playlists, files,
remote URLs, streams it pulls, request queues it fills. The script vouches
for what they mean to send, the media, requests and metadata they name
(§2, U4). It does not vouch for their form: a trusted source still sends
broken bytes by accident.

**Untrusted:**

- **Peers** that nobody vouched for: anything connecting to a listener
  before it is authenticated, and an authenticated peer beyond what its
  credentials allow.
- **The form of any content**, whatever its source: malformed media,
  metadata and playlists.
- Any value derived from the two above. A value stays untrusted through
  every function that copies, slices or concatenates it.

Rationale: the script language and its standard library are too large for
Liquidsoap to protect a script from itself. What Liquidsoap owns is what
reaches a script from parties nobody vouched for, what its defaults expose,
and the properties it promises.

## 2. User contracts

What the script author vouches for, and what Liquidsoap owes so that they
can. A user contract Liquidsoap gives no means to honour is a gap on
Liquidsoap's side.

| #   | The script vouches for                                                                                                       | Liquidsoap owes                                                                                                            |
| --- | ---------------------------------------------------------------------------------------------------------------------------- | -------------------------------------------------------------------------------------------------------------------------- |
| U1  | **The script is code**: what it runs, writes, serves and binds, including what its HTTP handlers and server commands accept. | Documentation of every interface that runs code (`process.run`, `eval`, the template side of `%`).                         |
| U2  | **Credentials**: changing default credentials, keeping secrets, sending them only over encrypted transports.                 | Documentation that default credentials are placeholders; secrets never disclosed by Liquidsoap (§3).                       |
| U3  | **Network exposure**: who can reach what the script opens.                                                                   | Safe defaults, a bind address setting for every listener, documentation of what each listener allows.                      |
| U4  | **Content sources**: who supplies playlists, requests, files, streams and remote URLs, and the transport they use.           | Documentation of what a source can make Liquidsoap do (request protocols, control metadata); a way to trust a source less. |
| U5  | **Strings it composes**: escaping values it puts in commands, queries, paths and headers.                                    | A safe primitive for every target language the standard library lets a script reach, documented where the risk is (§4).    |
| U6  | **The host**: not running as root, permissions of the directories it uses, up-to-date libraries.                             | A warning when running as root.                                                                                            |

Default credentials, such as the `hackme` password of harbor inputs and
icecast outputs, are a placeholder under U2: keeping them is the script's
choice.

## 3. Security contracts

Untrusted input, whatever its form and volume:

1. MUST NOT run code, in Liquidsoap or in any other language, unless the
   script passed it to an interface that runs code.
2. MUST NOT read, write or list a file the script did not name or confine
   to a directory.
3. MUST NOT get past an authentication or authorization check.
4. MUST NOT stop the process or the streaming of anything but itself. A
   peer that misbehaves is a peer fault and malformed content is an item
   fault ([faults.md](faults.md#0-the-rule)), contained to the connection
   or request concerned.
5. MUST NOT make Liquidsoap hold memory, time, descriptors or threads on its
   behalf without a bound ([principle 10](principles.md#streaming)).

Beyond that rule, a **security contract** is a feature whose name,
documentation, parameters or settings promise a security property, so that
a user relies on it instead of protecting themselves. Authentication, TLS
verification, confinement of served files and argument quoting are
contracts.

Contracts come in three kinds:

- **Explicit**: the promise is stated.
- **Implied**: a user would reasonably read a promise the documentation
  never makes, from a name or a description. Each one MUST be resolved,
  either by honouring it or by rewording the documentation so it no longer
  promises.
- **None by design**: the feature has no security property, as telnet has
  no authentication. Its documentation MUST say so, and its default MUST
  NOT expose it to peers.

Every contract:

1. Has one owner, the document of the component that offers it, listed in
   the inventory (§7).
2. Holds on every implementation that offers it. A promise made by
   `http.get` holds for every transport `http.get` can use.
3. Fails closed. An authentication backend that errors or times out
   refuses; a certificate that cannot be checked is rejected.
4. Has negative conformance checks, each seen to fail
   ([testing.md](testing.md#1-a-pass-must-be-able-to-say-no)): wrong,
   empty and missing credentials refused; a certificate for another host
   refused; an escaping path refused.

A default that exposes a feature to peers, such as a bind address or a
listener enabled without being asked for, is part of that feature's
contract. Default credentials are not (§2, U2).

## 4. Strings in other languages

Interpolation `"#{e}"` is resolved on string literals, when the script is
parsed. A runtime value is never parsed as Liquidsoap code, except by
`eval`, and never as a template, except as the template argument of `%`.
Both are interfaces that run code (§2, U1).

The raw string syntax `{|...|}` keeps a literal verbatim. It protects a
literal that contains `#{` from being interpolated, such as a shell or
JavaScript snippet, and nothing else: a runtime value inserted into a
string is never escaped by it.

Where a value ends up in another language (shell, SQL, JSON, XML, HTML,
URLs, HTTP headers, playlists written to disk, FFmpeg filter graphs,
request URIs such as `annotate:`):

1. **When the standard library composes the string, escaping is
   Liquidsoap's.** This includes substitutions Liquidsoap makes into a
   template the script wrote. It MUST use an escaper for the target
   language that is complete for it, and the result is a contract (§3).
2. **When the script composes the string, escaping is the script's**
   (§2, U5), provided a safe primitive exists for the target language and
   the documentation of every interface taking a command, query or template
   points to it.
3. **A string is parsed once.** Substituted data is never scanned again as
   a template, a command line or Liquidsoap code.
4. **Data never selects an interpreter.** Content and peers do not choose
   the parser, demuxer, protocol, decoder options or command that handles
   them, beyond what the script vouched for (§2, U4).

## 5. Rating

An issue is rated on who can trigger it and what it does. Issues covered
by a user contract (§2) are rated on what Liquidsoap owes under it: a
missing primitive or missing documentation.

**Reach**, from widest:

| Reach | Who                                                                  |
| ----- | -------------------------------------------------------------------- |
| R1    | Unauthenticated peer                                                 |
| R2    | Malformed content, from any source                                   |
| R3    | Authenticated peer, beyond what its credentials allow                |
| R4    | Local user of the host, without access to the script or its settings |

**Impact**, from worst:

| Impact | What                                                                                                   |
| ------ | ------------------------------------------------------------------------------------------------------ |
| I1     | Code execution, memory corruption                                                                      |
| I2     | File access, authentication bypass, disclosure of a secret                                             |
| I3     | Process down: crash, hang, unbounded growth                                                            |
| I4     | Degradation beyond the attacker's own connection                                                       |
| I5     | Minor: version disclosure, markup injection on a status page, failure of the attacker's own connection |

**Tier:**

|     | R1  | R2  | R3  | R4  |
| --- | --- | --- | --- | --- |
| I1  | P0  | P0  | P1  | P2  |
| I2  | P0  | P1  | P2  | P2  |
| I3  | P1  | P1  | P2  | P3  |
| I4  | P2  | P2  | P3  | P3  |
| I5  | P3  | P3  | P3  | –   |

Adjustments:

- **Contract breach**: one tier higher, and never below P1. The user relied
  on the promise instead of their own protection.
- **Unusual configuration**: one tier lower when the issue needs a setup
  that neither the defaults nor the documentation lead to.

Rationale: a process that stops takes a station off the air, so I3 ranks
above degradation of a single peer.

## 6. Handling

| Tier           | Handling                                                                                                                                    |
| -------------- | ------------------------------------------------------------------------------------------------------------------------------------------- |
| P0, P1, breach | Security advisory and fixed release ([SECURITY.md](../../SECURITY.md)); fixed before disclosure when an unauthenticated peer can exploit it |
| P2             | Pull request with a `CHANGES.md` entry                                                                                                      |
| P3             | Issue, fixed when convenient                                                                                                                |

Every fix comes with a check that fails without it.

## 7. Contract inventory

The owner column names the document that states the contract in full; a
component without a specification yet is owned here until it has one.

| Contract                         | Kind           | Promise                                                                                                                                                                                  | Owner                                                           |
| -------------------------------- | -------------- | ---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | --------------------------------------------------------------- |
| Harbor source authentication     | Explicit       | Only valid credentials take a mount, over HTTP, ICY and websocket                                                                                                                        | this document                                                   |
| `icecast.server` authentication  | Explicit       | Source, admin and listener access as configured; url-auth fails closed                                                                                                                   | [icecast-server](../libs/extra/spec/icecast-server/url-auth.md) |
| `icecast.server` address privacy | Explicit       | Listener addresses appear only as configured                                                                                                                                             | [icecast-server](../libs/extra/spec/icecast-server/README.md)   |
| TLS server                       | Explicit       | Connections use the configured certificate and current protocols                                                                                                                         | this document                                                   |
| TLS client                       | Explicit       | The peer is the host named, or the connection fails, on every transport                                                                                                                  | this document                                                   |
| HTTP client redirects            | Implied        | A redirect stays on HTTP(S), never goes from https to plain http unless `settings.http.allow_insecure_https_redirect` is set, is bounded, and does not carry credentials to another host | this document                                                   |
| SRT encryption                   | Explicit       | Traffic is encrypted; a peer without the passphrase is refused                                                                                                                           | [srt](../core/optionals/srt/spec/README.md)                     |
| `harbor.http.static` confinement | Explicit       | Only files under the served directory are served                                                                                                                                         | this document                                                   |
| `process.quote`                  | Explicit       | The result is exactly one literal shell argument                                                                                                                                         | this document                                                   |
| `process:` and `process.uri`     | Explicit       | Only `$(input)`, `$(output)` and `$(colon)` are substituted, quoted                                                                                                                      | this document                                                   |
| Metadata substituted by outputs  | Implied        | Metadata Liquidsoap substitutes into a command or a path is quoted or confined                                                                                                           | this document                                                   |
| Sandbox                          | Explicit       | Processes see only the configured paths and environment                                                                                                                                  | this document                                                   |
| Metadata and playlist parsers    | Implied        | Malformed input fails the request, bounded in memory and time                                                                                                                            | this document                                                   |
| Secret redaction                 | Implied        | Passwords stay out of logs, help and status pages unless `harbor.verbose`                                                                                                                | this document                                                   |
| Bind addresses                   | Explicit       | Listeners bind only where the settings say                                                                                                                                               | this document                                                   |
| `harbor.max_connections`         | Explicit       | Bounds the requests a port reads at once                                                                                                                                                 | this document                                                   |
| `harbor.header_timeout`          | Explicit       | Bounds the time a client takes to send its request                                                                                                                                       | this document                                                   |
| Request resolution               | None by design | A request URI can use any protocol (§2, U4)                                                                                                                                              | this document                                                   |
| Telnet server                    | None by design | No authentication; bound to `127.0.0.1`, off by default                                                                                                                                  | this document                                                   |
| `process.run`, `eval`            | None by design | Run what the script gives them (§2, U1)                                                                                                                                                  | this document                                                   |

## 8. Out of scope

- The script, its settings and its command line (§1), and what the user
  contracts leave to the script (§2).
- Vulnerabilities of libraries Liquidsoap links to (FFmpeg, OpenSSL,
  libsrt, codecs), except how Liquidsoap uses them and which inputs it lets
  peers send to them.
- Denial of service by volume alone, which a single process cannot
  prevent: bandwidth floods, connection floods past the operating system's
  limits.
