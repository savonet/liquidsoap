#!/bin/bash

set -e

if [ -n "${GITHUB_HEAD_REF}" ]; then
  BRANCH="${GITHUB_HEAD_REF#refs_heads_}"
else
  BRANCH="${GITHUB_REF}"
fi

BRANCH="${BRANCH#refs_heads_}"
BRANCH="${BRANCH#refs/heads/}"
BRANCH="${BRANCH#refs/tags/}"
BRANCH="${BRANCH//\//_}"

echo "Detected branch: ${BRANCH}"

if [ "${IS_FORK}" == "true" ]; then
  echo "Branch is from a fork"
  IS_FORK=true
fi

# The pre-release part of version tag $1: rc2 for v2.5.0-rc2, nothing for
# v2.5.0. A tag naming another version than the tree, or any other suffix, fails
# the build: packaged as the plain version, it would collide with the final
# release. Leading zeros are refused because rc01 and rc1 compare equal.
prerelease() {
  local version suffix
  version=$(sed -n 's/^version: "\(.*\)"$/\1/p' opam/liquidsoap.opam)
  case "$1" in
    "v${version}") return 0 ;;
    "v${version}-"*) suffix="${1#"v${version}-"}" ;;
    *)
      echo "Tag $1 does not match version ${version}" >&2
      return 1
      ;;
  esac
  if [[ ! "${suffix}" =~ ^(alpha|beta|rc)[1-9][0-9]*$ ]]; then
    echo "Unsupported pre-release suffix ${suffix} in tag $1" >&2
    return 1
  fi
  echo "${suffix}"
}

RELEASE_TAG="${BRANCH}"
PRERELEASE=
IS_ROLLING_RELEASE=
IS_RELEASE=
DOCKER_RELEASE=
SUPPORTED=

# Released tags predate the matrix and are rebuilt from their own checkout.
RELEASE_MATRIX=".github/release-matrix.json"
# shellcheck disable=SC2016 # $branch is a jq variable
MATRIX_QUERY='map(select(.branch == $branch)) | first // empty'
ENTRY=
if [ "${IS_FORK}" != "true" ] && [ -f "${RELEASE_MATRIX}" ]; then
  ENTRY=$(jq -c --arg branch "${BRANCH}" "${MATRIX_QUERY}" "${RELEASE_MATRIX}")
fi

if [ -n "${ENTRY}" ]; then
  echo "Branch is rolling release branch"
  RELEASE_TAG=$("$(dirname "$0")/release-channels.sh" |
      awk -F'\t' -v branch="${BRANCH}" '$2 == "rolling" && $3 == branch { print $1 }')
  IS_ROLLING_RELEASE=true
  DOCKER_RELEASE=true
  # A cycle still in development publishes rolling builds but builds as a
  # development branch.
  SUPPORTED=$(echo "${ENTRY}" | jq -r .supported)
  if [ "${SUPPORTED}" != "wip" ]; then
    IS_RELEASE=true
  fi
elif [ "${IS_FORK}" != "true" ] && [[ "${BRANCH}" =~ ^v[0-9]+\.[0-9]+\.[0-9]+ ]]; then
  echo "Branch is release branch"
  IS_RELEASE=true
  DOCKER_RELEASE=true
  PRERELEASE=$(prerelease "${BRANCH}")
else
  echo "Branch is not release branch"
fi

FEDORA_VERSION=$(cat .github/fedora-version)
BUILD_OS="[\"debian_trixie\", \"debian_forky\", \"ubuntu_plucky\", \"ubuntu_resolute\", \"ubuntu_noble\", \"fedora_${FEDORA_VERSION}\", \"alpine\"]"
BUILD_PLATFORM='["amd64", "arm64"]'
BUILD_INCLUDE='[{"platform": "amd64", "runs-on": "ubuntu-24.04", "alpine-arch": "x86_64", "docker-debian-os": "trixie"}, {"platform": "arm64", "runs-on": "ubuntu-24.04-arm", "alpine-arch": "aarch64", "docker-debian-os": "trixie"}]'

SHA=$(git rev-parse --short HEAD)

# One stamp for the whole build: taken from the commit rather than the clock, so
# every job of a build -- both architectures, every distribution -- labels the
# same commit with the same version. Rolling versions are ordered by it.
BUILD_STAMP=$(TZ=UTC git log -1 --format=%cd --date=format-local:%Y%m%d%H%M%S)

SAVE_TRACES=
if [ "${IS_FORK}" != "true" ]; then
  if [ "${IS_RELEASE}" != "true" ]; then
    SAVE_TRACES=true
  elif [ "$(echo "${ENTRY:-null}" | jq -r '.save_traces // false')" = "true" ]; then
    SAVE_TRACES=true
  fi
fi

if [ -n "${SAVE_TRACES}" ]; then
  echo "Save tests traces"
else
  echo "Disable tests traces upload"
fi

# A pre-release line still lives on main with its unreleased synced modules.
if [ "${IS_RELEASE}" != "true" ] || [ "${SUPPORTED}" == "pre-release" ]; then
  PIN_SYNCED=true
else
  PIN_SYNCED=
fi

if [ "${IS_RELEASE}" != "true" ] || [ "${IS_ROLLING_RELEASE}"  == "true" ]; then
  echo "Build is a snapshot"
  IS_SNAPSHOT=true
else
  IS_SNAPSHOT=
fi

MINIMAL_EXCLUDE_DEPS="alsa ao bjack camlimages dssi fdkaac flac frei0r gd graphics irc-client-unix ladspa lame lastfm lilv lo mad magic ogg opus osc-unix portaudio pulseaudio samplerate shine soundtouch speex srt tls theora tsdl sqlite3 vorbis sdl-liquidsoap"

# One test job per directory, found rather than listed so that a new tests
# directory gets a job. src/dune and each tests directory define citest.
# shellcheck disable=SC2016 # \(.) is jq interpolation
TEST_TARGETS=$(git grep -lw citest -- 'tests/*/dune' 'tests/*/dune.inc' | cut -d/ -f2 | sort -u |
    jq -Rnc '[{name: "citest-src", target: "@src/citest"}]
      + [inputs | {name: "citest-\(.)", target: "@tests/\(.)/citest"}]
      + [{name: "doctest", target: "@doctest"}, {name: "mediatest", target: "@mediatest"}]')
echo "Test targets: ${TEST_TARGETS}"

# The checkout is the merge commit: its first parent is the base.
CHANGED_FILES=
if [ "${GITHUB_EVENT_NAME}" = "pull_request" ] || [ "${GITHUB_EVENT_NAME}" = "merge_group" ]; then
  CHANGED_FILES=$(git diff --name-only HEAD^1 HEAD)
fi

# Whether files changed and all of them match extended regexp $1.
only_changed() {
  [ -n "${CHANGED_FILES}" ] && ! echo "${CHANGED_FILES}" | grep -qvE "$1"
}

# Top-level documents are read by lint only; doc/ feeds the doc tests.
MD_ONLY=
LIQ_ONLY=
if only_changed '^[^/]*\.md$'; then
  echo "Only top-level markdown files changed"
  MD_ONLY=true
  LIQ_ONLY=true
elif only_changed '\.liq$|^[^/]*\.md$'; then
  echo "Only .liq and top-level markdown files changed"
  LIQ_ONLY=true
fi

OCAML_VERSION=$(cat .github/ocaml-version)
echo "OCaml version to build: ${OCAML_VERSION}"

{
  echo "branch=${BRANCH}"
  echo "release_tag=${RELEASE_TAG}"
  echo "is_release=${IS_RELEASE}"
  echo "pin_synced=${PIN_SYNCED}"
  echo "prerelease=${PRERELEASE}"
  echo "build_os=${BUILD_OS}"
  echo "build_platform=${BUILD_PLATFORM}"
  echo "build_include=${BUILD_INCLUDE}"
  echo "docker_release=${DOCKER_RELEASE}"
  echo "is_rolling_release=${IS_ROLLING_RELEASE}"
  echo "sha=${SHA}"
  echo "build_stamp=${BUILD_STAMP}"
  echo "s3-artifact-basepath=s3://liquidsoap-artifacts/${GITHUB_WORKFLOW}/${GITHUB_RUN_NUMBER}"
  echo "is_fork=${IS_FORK}"
  echo "minimal_exclude_deps=${MINIMAL_EXCLUDE_DEPS}"
  echo "save_traces=${SAVE_TRACES}"
  echo "is_snapshot=${IS_SNAPSHOT}"
  echo "test_targets=${TEST_TARGETS}"
  echo "liq_only=${LIQ_ONLY}"
  echo "md_only=${MD_ONLY}"
  echo "ocaml_version=[\"${OCAML_VERSION}\"]"
  echo "ocaml_ci_version=${OCAML_VERSION}"
  echo "ocaml_docker_release_version=${OCAML_VERSION}"
} >> "${GITHUB_OUTPUT}"
