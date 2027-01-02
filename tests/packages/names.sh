#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

commit_package up v1 "hello v1"
commit_package up v2 "hello v2"
echo '{"title": "My radio \u00e9", "other": [1, 2.5, null]}' > liq_pkg.json

run "add with a name" --add-package hello "git:file://$work/up#tag=v1"
normalize < liq_pkg.json
printf '%%package "hello"\nhello()\n' > script.liq
run "run" script.liq
installed
run "change the version" --add-package hello "git:file://$work/up#tag=v2"
normalize < liq_pkg.json
run "run" script.liq
installed

echo '{"packages": {"hello": {"src": "git:file://'"$work"'/up#tag=v1", "skipCompatibilityCheck": true}, "extra": "git:nowhere"}}' > liq_pkg.json
run "unused, run" script.liq
run "unused, check" --check script.liq
run "unused, install" --install-packages script.liq
run "add keeps the options" --add-package hello "git:file://$work/up#tag=v2"
normalize < liq_pkg.json

echo '%package "nope"' > script.liq
run "not declared" script.liq
echo '%package "../up"' > script.liq
run "not a name" script.liq
echo '%package "git:address"' > script.liq
run "an address" script.liq
run "add without a name" --add-package "git:file://$work/up#tag=v1" | sed -n "1,2p"
run "add with a bad name" --add-package my-package "git:file://$work/up#tag=v1"
echo '{"packages": {"hello": {}}}' > liq_pkg.json
echo '%package "hello"' > script.liq
run "no src" script.liq
