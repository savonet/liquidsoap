#!/bin/sh

set -e

CPU_CORES="$1"

export CPU_CORES
export LIQUIDSOAP_INSTALL_NO_OPTIONAL_FAIL=true

eval "$(opam config env)"

echo "::group::Checking out CI commit"

if [ -d /tmp/liquidsoap ]; then
  cd /tmp/liquidsoap
else
  git clone --depth 1 https://github.com/savonet/liquidsoap.git /tmp/liquidsoap
  cd /tmp/liquidsoap
fi

git fetch --depth 1 origin "$GITHUB_SHA"
git checkout "$GITHUB_SHA"

echo "::endgroup::"

echo "::group::Setting up specific dependencies"

opam update

export PKG_CONFIG_PATH=/usr/local/lib/pkgconfig:/usr/share/pkgconfig/pkgconfig

# camomile 2.1.0 dropped Config.Default, used by the charset code.
opam pin -y -n add camomile 2.0.0
opam pin -y add re 1.13.2
# tsdl-ttf 0.7 regressed the Linux dlopen path back to the unversioned
# libSDL2_ttf.so, which is only in the dev package on Alpine. Pin to 0.6
# until https://github.com/sanette/tsdl-ttf/issues/14 is resolved.
opam pin -y add tsdl-ttf 0.6
# mm 0.8.7 changed the Image.Bitmap.Font API used by 2.4.x.
opam pin -y add mm 0.8.6
# The minimal build has these removed on purpose.
if [ -z "${LIQ_BUILD_MIN}" ]; then
  for pkg in ogg flac vorbis opus; do
    opam pin -ny add "$pkg" https://github.com/savonet/ocaml-xiph.git
  done
  opam reinstall -y --no-depexts ogg flac vorbis opus
fi

echo "::endgroup::"

echo "::group::Cleaning up cache"

rm -rf /var/cache/liquidsoap/* "$HOME"/.cache/liquidsoap/*

echo "::endgroup::"

echo "::group::Compiling"

dune build --profile=release

echo "::endgroup::"

echo "::group::Print build config"

dune exec -- liquidsoap --build-config

echo "::endgroup::"
