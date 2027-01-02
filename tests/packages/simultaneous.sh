#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

# Each command changes the same files and the same store.
commit_package up v1 "hello"
for n in 1 2 3 4 5 6; do
  git -C up tag "t$n"
  liquidsoap --add-package "p$n" "git:file://$work/up#tag=t$n" > "$n.log" 2>&1 < /dev/null &
done
wait
grep '"p[0-9]"' liq_pkg.json | tr -d , | normalize | sort
normalize < liq_lock.json
installed
