# Packages

A package is a directory of liquidsoap scripts that somebody else maintains. Once it is installed, a script loads it by name, which defines a variable:

```liquidsoap
%package "audioscrobbler"

audioscrobbler.submit(username="me", password="secret", metadata)
```

## Using a package

Run this next to your script, with the address of the package:

```
liquidsoap --add-package "github:user/audioscrobbler#tag=v1.0.0"
```

It installs the package and prints the line to add to your script. It also writes:

- `liq_pkg.json`, which says where each package comes from. You can edit it.
- `liq_lock.json`, which keeps the exact version of every package that is used. Do not edit it.

Keep both files with your script, in version control for instance.

The package says what it is called. To use another name, write it before the address. It must be a valid variable name: `my_package`, not `my-package`. This is how a script uses two versions of a package:

```
liquidsoap --add-package old_audioscrobbler "github:user/audioscrobbler#tag=v0.9.0"
```

### Installing on another machine

Run this in the directory of `liq_pkg.json`, when preparing a machine or building a Docker image:

```
liquidsoap --install-packages
```

It installs the packages that `liq_pkg.json` declares, in the versions of `liq_lock.json`. Packages that are not in `liq_lock.json` are added to it.

Running a script never installs anything: when a package is missing, the script does not start.

Installed packages are read from disk, without using the network.

### Where packages are stored

Packages are in the `packages` directory of the [user and system caches](./script_lifecycle.md#cache-locations), by default `~/.cache/liquidsoap/packages` and `/var/cache/liquidsoap/packages`. They are looked for in both, and installed in the first one. All the scripts share them, and several versions of a package can be there side by side.

When liquidsoap runs as another user, a service for instance, install the packages where this user finds them:

```
LIQ_CACHE_USER_DIR=/var/cache/liquidsoap liquidsoap --install-packages
```

`liquidsoap --clear-packages` removes the packages of the user, including the versions that no script uses any more. Run `--install-packages` again afterwards, next to each `liq_pkg.json`.

### Changing the version

Run `--add-package` again with the new address, or change it in `liq_pkg.json` and run `liquidsoap --install-packages`.

A branch, as in `github:user/audioscrobbler#branch=main`, changes over time, but `liq_lock.json` keeps the version that you installed. Run `--add-package` again to get the latest one.

### Passwords and keys

The programs that install packages use the environment of liquidsoap, so this is where passwords and keys go, and not in `liq_pkg.json`. For instance:

```sh
export GIT_SSH_COMMAND="ssh -i /etc/liquidsoap/deploy_key"
liquidsoap --install-packages
```

## `liq_pkg.json`

The same file describes a script, or a package for the people who use it:

```json
{
  "name": "audioscrobbler",
  "description": "Submit tracks to Last.fm",
  "version": "1.0.0",
  "license": "GPL-2.0-or-later",
  "author": "Jane Doe <jane@example.org>",
  "liquidsoap": { "min": "2.5.0", "max": "2.6" },
  "packages": {
    "foo": "github:user/foo#tag=v1.0.0",
    "bar": {
      "src": "github:user/bar#tag=v2.1.0",
      "skipCompatibilityCheck": true
    }
  }
}
```

- Everything is optional. Unknown fields are ignored.
- `name` is the variable that a package defines, unless the script chooses another one. It must be a valid variable name.
- `license` is an [SPDX identifier](https://spdx.org/licenses/) or expression, as in opam packages.
- `author` is a name and an email address.
- `--add-package` shows `name`, `version`, `description`, `license` and `author`.
- `liquidsoap` is the oldest and the newest version that the package supports. With `"max": "2.6"`, all the 2.6.x versions are supported.
- `packages` are the names that `%package` can use. Liquidsoap refuses a package that does not support its version, unless `skipCompatibilityCheck` is set.

`--check` warns about the packages that are declared but not used by the script.

## Where packages come from

The part of an address before the first `:` is the protocol.

### `github` and `git`

```
github:OWNER/REPOSITORY#OPTIONS
git:URL#OPTIONS
```

`github:` is for the repositories of GitHub. `git:` takes any URL that `git` understands, for instance `git:https://gitlab.com/user/repository.git` or `git:git@example.org:user/repository.git`.

Options are separated by `&`, as in `github:user/packages#tag=v1.0.0&path=audioscrobbler`:

| Option           | Meaning                                                                             |
| ---------------- | ----------------------------------------------------------------------------------- |
| `tag=NAME`       | A tag.                                                                              |
| `branch=NAME`    | A branch.                                                                           |
| `commit=HASH`    | A commit, with its full hash.                                                       |
| `ref=NAME`       | Any other reference, for instance `refs/pull/12/head` for a pull request on GitHub. |
| `path=DIRECTORY` | The directory of the package, when it is not the root of the repository.            |

Only one of `tag`, `branch`, `commit` and `ref` can be used. Without them, the package comes from the default branch.

With `path`, a repository can contain several packages. Only this directory is installed, so a package cannot include files from the rest of the repository.

Repositories using SHA-256 are not supported.

The `git` program must be installed. Private repositories work when it can already access them without asking for a password. For those of GitHub with an SSH key, use `git:git@github.com:user/repository.git`.

### `file`

```
file:../path/to/directory
```

The package is used where it is, without installing it, and your changes are used the next time the script starts. This is useful to work on a package, or to keep one with your script. A relative path starts from the directory of the script, or of the package that needs it.

`liq_lock.json` lists these packages, but does not say what they contain. To make sure that a local package does not change, put it in a git repository and use `git:file:///path/to/directory#commit=HASH`.

### Your own

Protocol `foo` is a program named `liquidsoap-package-foo`, found in the `PATH`, or `liquidsoap-package-foo.exe` on Windows. It is called with two arguments, the address and an empty directory. It must put the package in the directory, and print what goes in `liq_lock.json`:

```json
{ "url": "foo:address", "checksum": "anything" }
```

- `url` is the address to use the next time, with the protocol. If the address can designate several versions, print one that designates this version.
- `checksum` is anything that changes with the content, such as a hash or a commit. The next time, liquidsoap refuses the package when it is different. Without it, nothing is verified.

Here is one for an archive on Amazon S3:

```sh
#!/bin/sh
# liquidsoap-package-s3: "s3:bucket/package.tar.gz"
set -e
archive=$(mktemp)
trap 'rm -f "$archive"' EXIT
aws s3 cp --quiet "s3://$1" "$archive" >&2
tar -xzf "$archive" -C "$2"
checksum=$(sha256sum < "$archive" | cut -d " " -f 1)
echo "{\"url\": \"s3:$1\", \"checksum\": \"$checksum\"}"
```

- Print everything else on the standard error, and exit with a status other than 0 when something fails.
- It gets the environment of liquidsoap, with [passwords and keys](#passwords-and-keys).
- The address comes from the script or from another package. Quote it, and never run it as a command.

`git` and `github` are such programs, installed with liquidsoap. A program of the same name that comes first in the `PATH` replaces them.

## Publishing a package

Put a `main.liq` at the root of a git repository, or in a directory of it, and push a tag. Add a `liq_pkg.json` with at least the `name` of the package, which must be a valid variable name. The `license` tells people what they can do with it.

Define what the script can use with `let export` and `def export`:

```liquidsoap
api_url = "https://ws.audioscrobbler.com/2.0/"

let export version = "1.0.0"

def export submit(~username, ~password, metadata) =
  # ...
end
```

`%package "audioscrobbler"` then defines `audioscrobbler.version` and `audioscrobbler.submit`. Nothing else is visible in the script, here `api_url`. To export a variable that is already defined, write `let export` with its name only:

```liquidsoap
version = "1.0.0"
let export version
```

If `main.liq` ends with a value, `audioscrobbler` is this value, with what is exported added to it. Use this for a package that is called as a function, with `audioscrobbler(...)`.

A package cannot add anything to an existing module such as `radio`, but the script can, with `let radio.foo = foo`. This goes for settings and errors too: export the ones that the package registers.

```liquidsoap
let settings.audioscrobbler =
  settings.make.void("Audioscrobbler settings")

let settings.audioscrobbler.api_key =
  settings.make(description="API key", "")

let export settings = settings.audioscrobbler
```

`let export` only has a meaning at the top level of `main.liq` and of the files that it includes. Elsewhere, it is the same as `let`.

`main.liq` can use `%include` for the other files of the package, and `%package` for the packages it needs. Each package has its own `packages`, and decides for them:

- Two packages can use the same name for different packages, or for different versions of one package. Each gets its own, and so does the script.
- A package is checked against the `skipCompatibilityCheck` of the package that needs it, not the one of the script.
- Their versions are kept in the `liq_lock.json` of the script. The one of a package is ignored.

Set `max` only when you know that a later version of liquidsoap does not work: it prevents people from upgrading until you publish another version of the package.

## Security

- **A package can do everything your script can**, such as running programs and reading files. Only use packages from people you trust.
- With `git:` and `github:`, `liq_lock.json` contains the commit to install. Nobody can change what your script loads, even by moving a tag. This says that the code is the one you installed first, not that it is safe.
- Installing a package does not run its code. It does contact the servers named by `liq_pkg.json` and by the packages, so do not use `--install-packages` with files you do not trust.
