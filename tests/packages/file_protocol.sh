#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

# Used where it is, without installing it.
mkdir -p radio package/nested
echo 'print("first")' > package/main.liq
echo '%package "file:../package"' > radio/script.liq
run "run" radio/script.liq
echo 'print("edited")' > package/main.liq
run "edited" radio/script.liq
ls radio
[ -e cache ] || echo "no cache"
run "install" --install-packages radio/script.liq
cat radio/liq_lock.json
installed

# A relative path starts from the package that needs it.
echo '{"packages": {"nested": "file:nested"}}' > package/liq_pkg.json
echo '%package "nested"' > package/main.liq
echo 'print("nested")' > package/nested/main.liq
run "nested" radio/script.liq
printf '%%package "file:%s/package"\n' "$work" > radio/script.liq
run "absolute" radio/script.liq

cd radio || exit 1
run "add" --add-package package file:../package
cat liq_pkg.json
run "no main.liq" --add-package file:..
run "no directory" --add-package file:nowhere
echo '{"packages": {"package": {"src": "file:../package", "checksum": "abc"}}}' > liq_pkg.json
echo '%package "package"' > script.liq
run "checksum" script.liq
