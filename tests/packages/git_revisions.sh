#!/bin/sh
# shellcheck disable=SC1091,SC2154

. ./helpers.sh

# A tag and a branch with the same name, and a reference of another kind.
commit_package up tagged "the tag"
git -C up checkout -q -B tagged
commit_package up other "the branch"
git -C up checkout -q --detach
commit_package up last "the reference"
git -C up update-ref refs/pull/1/head HEAD
git -C up checkout -q -B default
commit_package up default-tag "the default branch"

try() {
  echo "-- [$1]" | normalize
  echo "{\"packages\": {\"up\": \"git:file://$work/up$1\"}}" > liq_pkg.json
  printf '%%package "up"\nhello()\n' > script.liq
  liquidsoap --install-packages script.liq 2>&1 | normalize |
    sed -e '/^fatal/d' -e '/^At /d' -e '/^%package/d' -e '/^$/d'
  liquidsoap --no-cache script.liq 2>&1 | grep '^the ' || true
}

try ""
try "#tag=tagged"
try "#branch=tagged"
try "#ref=refs/pull/1/head"
try "#commit=$(git -C up rev-parse refs/pull/1/head)"
try "#branch=other"
try "#tag=tagged&branch=tagged"
try "#tga=tagged"
try "#tagged"
try "#tag="
