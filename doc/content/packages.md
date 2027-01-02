# Packages

A package is a directory of liquidsoap scripts that somebody else maintains. Your script says where it is and exactly which version it wants:

```liquidsoap
%package "git:github.com/user/repository@v1.0.0#8f2c1e0d5b7a4936c1f08e2d7b6a5c4f3e2d1c0b"

# What the package defines can be used from here.
```

This loads the `main.liq` of the package, as `%include` does with a file.

## Using a package

Ask liquidsoap for the line to add to your script:

```
liquidsoap --add-package git:github.com/user/repository@v1.0.0
```

The package is installed in the `liq_packages` directory of the current directory, along with the packages it needs, and the line is printed. Paste it in your script.

Liquidsoap does not download anything unless you ask for it. On another machine, or after changing the version, loading the script fails and tells you that the package is missing. There are two ways to install it:

- `liquidsoap --install-packages script.liq` installs what the script needs, and exits. Use it when preparing a machine or building a Docker image.
- `liquidsoap --auto-install-packages script.liq` installs what is missing, then starts the script. Setting `LIQ_AUTO_INSTALL_PACKAGES=true` in the environment does the same. If a package cannot be installed, the script does not start.

An installed package is read from disk, without using the network.

Packages are installed in `liq_packages`, next to the script. Set `LIQ_PACKAGES_DIR` to use another directory, for instance when liquidsoap runs as a user who cannot write next to the script.

## Security

- **A package can do everything your script can**, such as running programs and reading files. Only use packages from people you trust.
- With `git:`, the commit at the end of the line decides what is installed. Nobody can change what your script loads, even by moving the tag, which is only there for you to read. This says that the code is the one you chose, not that it is safe.
- Installing a package does not run its code. It does contact the servers named in the script and in its packages, so do not use `--install-packages` or `--auto-install-packages` with a script you do not trust.

## Where packages come from

The part before the first `:` is the protocol.

### `git`

```
git:REPOSITORY[@TAG]#COMMIT
```

`git:github.com/user/repository` uses `https://github.com/user/repository`. Any git host works. Write the whole URL to use something else, for instance `git:ssh://git@github.com/user/repository` or `git:git@github.com:user/repository`. Private repositories work when `git` can already access them without asking for a password.

The `git` program must be installed.

### `file`

```
file:/absolute/path/to/directory
```

The directory is linked, so your changes to it are used the next time the script starts. This is useful to work on a package: replace its `git:` line until you are done. To load a file relative to your script, use `%include`.

### Your own

Protocol `foo` is a program named `liquidsoap-package-foo`, found in the `PATH`. It is called with two arguments, the address and an empty directory. It must put the package in the directory and print the address. Here is one for Amazon S3:

```sh
#!/bin/sh
# liquidsoap-package-s3: %package "s3:bucket/path"
set -e
aws s3 cp --quiet --recursive "s3://$1" "$2" >&2
echo "$1"
```

- If the address can designate different contents over time, print one that cannot. Liquidsoap refuses to load a package when the printed address is not the one in the script, and shows the line to use. This is how `git:` requires a commit.
- Print everything else on the standard error, and exit with a status other than 0 when something fails.
- The address comes from the script or from another package. Quote it, and never run it as a command.

`git` and `file` are such programs, installed with liquidsoap. A program of the same name that comes first in the `PATH` replaces them.

## Publishing a package

Put a `main.liq` at the root of a git repository and push a tag. That is all.

- `main.liq` can use `%include` for the other files of the package, and `%package` for the packages it needs.
- Everything is defined directly in the script of the user. Put your functions under one name to avoid conflicts:

```liquidsoap
my_package = ()

def my_package.greet(name) =
  print("Hello #{name}!")
end
```

If two packages load different versions of a third one, the last one loaded is used by what follows.
