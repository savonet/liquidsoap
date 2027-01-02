#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

mkdir package
echo 'print("first")' > package/main.liq
printf '%%package "file:%s/package"\n' "$work" > script.liq

run "add relative" --add-package file:package
run "run" script.liq
echo 'print("edited")' > package/main.liq
run "edited" script.liq

# The package is a link: what it designates is never removed.
mkdir no_main
touch no_main/keep
run "no main.liq" --add-package "file:$work/no_main"
ls no_main

echo '%package "file:package"' > script.liq
run "relative in a script" --auto-install-packages script.liq
run "not a directory" --add-package file:nowhere
