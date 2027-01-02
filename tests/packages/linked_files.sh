#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

# The files can be links, and keep what people wrote.
commit_package up v1 "hello v1"
mkdir config
echo '{"title": "\ud83d\ude00 radio"}' > config/real.json
chmod 600 config/real.json
ln -s config/real.json liq_pkg.json
run "add" --add-package up "git:file://$work/up#tag=v1"
[ -L liq_pkg.json ] && echo "still a link"
normalize < config/real.json
find config -type f -perm 600
