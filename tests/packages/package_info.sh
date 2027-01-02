#!/bin/sh
# shellcheck disable=SC1091,SC2154

. ./helpers.sh

mkdir package
echo 'print("loaded")' > package/main.liq
printf '%%package "file:%s/package"\n' "$work" > script.liq

version=$(liquidsoap --version | sed -n -E 's/^Liquidsoap ([0-9.]+).*/\1/p')
minor=${version%.*}

info() { echo "$1" > package/liq_pkg.json; }

info '{"title": "Hello", "version": "1.2", "description": "Says\u001b[31m hello", "other": [1]}'
run "title and description" --add-package "file:$work/package"

versions() {
  info "{\"title\": \"Hello\", \"liquidsoap\": $2}"
  run "$1" script.liq
}

versions "min, this version" "{\"min\": \"$version\"}"
versions "min, this minor version" "{\"min\": \"$minor\"}"
versions "min, later" '{"min": "99.0"}'
versions "max, this version" "{\"max\": \"$version\"}"
versions "max, this minor version" "{\"max\": \"$minor\"}"
versions "max, earlier" '{"max": "1.4"}'
versions "both" "{\"min\": \"1.4.1\", \"max\": \"99\"}"

info '{"liquidsoap": {"min": "99"}}'
run "no title" script.liq
run "check" --check script.liq

echo '{"packages": {"hello": {"src": "file:'"$work"'/package", "skipCompatibilityCheck": true}}}' > liq_pkg.json
run "declared, address in the script" script.liq
echo '%package "hello"' > script.liq
run "skipped" script.liq
echo '{"packages": {"hello": "file:'"$work"'/package"}}' > liq_pkg.json
run "not skipped" script.liq

# A package decides for the ones it needs, and the script does not.
mkdir outer
echo '%package "hello"' > outer/main.liq
cp liq_pkg.json outer/liq_pkg.json
printf '%%package "file:%s/outer"\n' "$work" > script.liq
echo '{"packages": {"hello": {"src": "file:'"$work"'/package", "skipCompatibilityCheck": true}}}' > liq_pkg.json
run "nested, not skipped" --install-packages script.liq
mv liq_pkg.json outer/liq_pkg.json
run "nested, skipped" script.liq
printf '%%package "file:%s/package"\n' "$work" > script.liq

# The versions are checked before the script, which may use a newer syntax.
echo '%%% not liquidsoap' > package/main.liq
run "syntax error" script.liq
echo 'print("loaded")' > package/main.liq

info '{"liquidsoap": {"min": "latest"}}'
run "not a version" script.liq
info '{"title": 1}'
run "not a string" script.liq
info '{"title": '
run "not json" script.liq
