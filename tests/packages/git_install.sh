#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

commit_package up v1 "hello v1"
package="git:file://$work/up@v1#$(commit_of up)"
printf '%%package "%s"\nhello()\n' "$package" > script.liq

run "not installed" script.liq
run "not installed, check" --check script.liq
installed
run "add" --add-package "git:file://$work/up@v1"
installed
rm -rf liq_packages
run "install" --install-packages script.liq
installed

# What is installed is used whatever happens to the repository.
commit_package up v1 "moved tag"
run "moved tag" script.liq
rm -rf liq_packages
run "moved tag, auto-install" --auto-install-packages script.liq
mv up gone
run "no repository" script.liq
run "no repository, check" --check script.liq
