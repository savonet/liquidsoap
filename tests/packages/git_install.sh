#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

commit_package up v1 "hello v1"
source="git:file://$work/up#tag=v1"
write_script up "$source"
echo "up()" >> script.liq

run "not installed" script.liq
run "not installed, check" --check script.liq
installed
run "install" --install-packages
installed
normalize < liq_lock.json

# The lock decides, whatever happens to the repository.
commit_package up v1 "moved tag"
run "moved tag" script.liq
rm -rf "$store"
run "moved tag, install" --install-packages
run "moved tag, run" script.liq
mv up gone
run "no repository" script.liq
mv gone up
run "add again" --add-package up "$source"
run "run" script.liq

# A full commit in the script still goes through the lock.
rm -rf "$store" liq_lock.json
echo 'print("in lib")' > up/lib/main.liq
commit up v2
write_script up "git:file://$work/up#path=lib&commit=$(commit_of up)"
run "commit, not locked" script.liq
run "commit, install" --install-packages
rm -rf "$store"
run "commit, locked" --install-packages
run "commit, run" script.liq

mkdir other
(cd other && run "no liq_pkg.json" --install-packages)
