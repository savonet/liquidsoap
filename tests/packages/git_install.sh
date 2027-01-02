#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

commit_package up v1 "hello v1"
source="git:file://$work/up#tag=v1"
printf '%%package "%s"\nhello()\n' "$source" > script.liq

run "not installed" script.liq
run "not installed, check" --check script.liq
run "not locked" --auto-install-packages script.liq
installed
run "install" --install-packages script.liq
installed
normalize < liq_lock.json

# The lock decides, whatever happens to the repository.
commit_package up v1 "moved tag"
run "moved tag" script.liq
rm -rf liq_packages
run "moved tag, locked" --auto-install-packages script.liq
run "moved tag, install" --install-packages script.liq
run "moved tag, run" script.liq
mv up gone
run "no repository" script.liq
mv gone up
run "add again" --add-package "$source"
run "run" script.liq

# Pinned in the script, a package needs no lock.
rm -rf liq_packages liq_lock.json
printf '%%package "git:file://%s/up#commit=%s"\nhello()\n' "$work" "$(commit_of up)" > script.liq
run "pinned in the script" --auto-install-packages script.liq
ls
