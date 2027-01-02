#!/bin/sh

# Sourced by every test. Each one prints what it does, and its output is
# compared with expected/<test>.expected.

set -eu

work=$(mktemp -d "${TMPDIR:-/tmp}/liq-packages-XXXXXX")
work=$(cd "$work" && pwd -P)
trap 'rm -rf "$work"' EXIT
cd "$work"

export LC_ALL=C
unset LIQ_AUTO_INSTALL_PACKAGES
# From a git hook, these designate the repository of liquidsoap.
# shellcheck disable=SC2046
unset $(git rev-parse --local-env-vars)
export LIQ_CACHE_USER_DIR="$work/cache"
store="$work/cache/packages"
export GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.org
export GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.org

# write_script NAME SOURCE: a script loading a package.
write_script() {
  echo "{\"packages\": {\"$1\": \"$2\"}}" > liq_pkg.json
  echo "%package \"$1\"" > script.liq
}

# commit_package REPOSITORY TAG MESSAGE: a package that is a function printing
# MESSAGE.
commit_package() {
  [ -d "$1" ] || git init -q "$1"
  mkdir -p "$1/lib"
  printf '%%include "lib/hello.liq"\nhello\n' > "$1/main.liq"
  echo "def hello() = print(\"$3\") end" > "$1/lib/hello.liq"
  commit "$1" "$2"
}

commit() {
  git -C "$1" add .
  git -C "$1" commit -q -m "$2"
  git -C "$1" tag -f "$2" > /dev/null
}

commit_of() { git -C "$1" rev-parse HEAD; }

# Drops what changes between runs: logs, temporary paths and commits.
normalize() {
  sed -E \
    -e '/^[0-9]{4}\/[0-9]{2}\/[0-9]{2} /d' \
    -e "s#$work#WORK#g" \
    -e 's/[0-9a-f]{40,64}/COMMIT/g' \
    -e 's/This is liquidsoap [^ ]+\. /This is liquidsoap VERSION. /' \
    -e 's#/packages/[a-z]+_[^/ ]*-[0-9a-f]{32}#/packages/ID#g' \
    -e 's/, char 0-[0-9]+:$/:/' \
    -e 's/ +$//'
}

# run TITLE ARGUMENTS...
run() {
  echo "== $1"
  shift
  status=0
  liquidsoap --no-cache "$@" > output.log 2>&1 < /dev/null || status=$?
  normalize < output.log
  echo "exit: $status"
}

# How many packages are stored: anything that a failed install left behind counts.
installed() {
  echo "-- stored: $(find "$store" -mindepth 1 -maxdepth 1 ! -name .lock 2> /dev/null | wc -l | tr -d ' ')"
}
