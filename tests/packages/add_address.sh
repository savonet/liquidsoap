#!/bin/sh
# shellcheck disable=SC1091,SC2154

. ./helpers.sh

commit_package up v1 "hello v1"
run "no name" --add-package "git:file://$work/up#tag=v1"
echo '{"name": "hello", "version": "2"}' > up/liq_pkg.json
commit_package up v2 "hello v2"
echo '{"name": "hello", "version": "3"}' > up/liq_pkg.json
commit_package up v3 "hello v3"

run "add" --add-package "git:file://$work/up#tag=v2"
run "another version" --add-package "git:file://$work/up#tag=v3"
normalize < liq_pkg.json
printf '%%package "hello"\nhello()\n' > script.liq
run "run" script.liq

# A package cannot take the place of another one.
mkdir other
echo 'print("other")' > other/main.liq
echo '{"name": "hello"}' > other/liq_pkg.json
run "same name" --add-package file:other
normalize < liq_pkg.json
run "same name, renamed" --add-package other file:other
run "same name, replaced" --add-package hello file:other
normalize < liq_pkg.json

name() {
  echo "{\"name\": $2}" > other/liq_pkg.json
  run "$1" --add-package file:other
}
name "not a variable name" '"my-package"'
name "empty" '""'
name "not a string" 1
normalize < liq_pkg.json
run "no address" --add-package hello | sed -n "1,2p"
