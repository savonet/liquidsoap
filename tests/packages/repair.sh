#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

# Adding a package again replaces what is stored.
commit_package up v1 "hello v1"
run "add" --add-package up "git:file://$work/up#tag=v1"
echo "up()" > uses
{ echo '%package "up"' && cat uses; } > script.liq
rm -r "$store"/git*/lib
run "broken" script.liq
run "add again" --add-package up "git:file://$work/up#tag=v1"
run "repaired" script.liq
installed
