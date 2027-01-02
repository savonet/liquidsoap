#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

# a and b both have a package named foo, in two versions.
commit_package foo v1 "foo v1"
commit_package foo v2 "foo v2"
for package in a b; do
  git init -q $package
  mkdir $package/lib
  printf '%%include "lib/module.liq"\n%s\n' $package > $package/main.liq
  printf '%%package "foo"\ndef %s() = foo() end\n' $package > $package/lib/module.liq
done
echo '{"packages": {"foo": "git:file://'"$work"'/foo#tag=v1"}}' > a/liq_pkg.json
echo '{"packages": {"foo": "git:file://'"$work"'/foo#tag=v2"}}' > b/liq_pkg.json
commit a v1
commit b v1

run "add a" --add-package a "git:file://$work/a#tag=v1"
run "add b" --add-package b "git:file://$work/b#tag=v1"
printf '%%package "a"\n%%package "b"\na()\nb()\n' > script.liq
run "run" script.liq
installed
normalize < liq_lock.json
# The names of a package are not those of the script.
printf '%%package "a"\n%%package "foo"\n' > script.liq
run "name of a nested package" script.liq

# A package stored once.
echo '{"packages": {"a": "git:file://'"$work"'/a#tag=v1", "foo": "git:file://'"$work"'/foo#tag=v1"}}' > liq_pkg.json
rm -rf "$store" liq_lock.json
run "shared" --install-packages
installed

# Installing at the same time gives complete packages.
rm -rf "$store"
for n in 1 2 3 4; do
  liquidsoap --no-cache --install-packages > "$n.log" 2>&1 < /dev/null || echo "failed" &
done
wait
echo "== together"
cat ./?.log | grep -c "^Installing"
installed
printf '%%package "a"\na()\n' > script.liq
run "run" script.liq
