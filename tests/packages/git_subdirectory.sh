#!/bin/sh
# shellcheck disable=SC1091,SC2154

. ./helpers.sh

# Two packages in one repository, the second one in a deeper directory.
commit_package all/one v1 "hello from one"
rm -rf all/one/.git
mkdir -p all/more
git init -q all
printf '%%package "one"\none\n' > all/more/main.liq
echo '{"packages": {"one": "git:file://'"$work"'/all#tag=v1&path=one"}}' > all/more/liq_pkg.json
mkdir -p all/deep
mv all/more all/deep/two
commit all v1

run "one" --add-package one "git:file://$work/all#tag=v1&path=one"
printf '%%package "one"\none()\n' > script.liq
run "run" script.liq
ls "$store"/*

run "two" --add-package two "git:file://$work/all#tag=v1&path=deep/two"
printf '%%package "two"\ntwo()\n' > script.liq
run "run" script.liq
normalize < liq_lock.json

rm -rf "$store"
run "from the lock" --install-packages
run "run" script.liq

run "root without main.liq" --add-package other "git:file://$work/all#tag=v1"
run "no such directory" --add-package other "git:file://$work/all#tag=v1&path=nope" | grep -v '^fatal'
run "outside" --add-package other "git:file://$work/all#tag=v1&path=../all" | grep -v '^fatal'
installed
