#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

commit_package up v1 "hello v1"
mkdir scripts
printf '%%package "git:file://%s/up#commit=%s"\nhello()\n' "$work" "$(commit_of up)" > scripts/script.liq

run "lock" --install-packages scripts/script.liq
rm -rf "$store"

# A script that is only checked must not turn this on with its own file.
echo LIQ_AUTO_INSTALL_PACKAGES=true > scripts/.env
run "in .env" --check scripts/script.liq
installed
export LIQ_AUTO_INSTALL_PACKAGES=false
run "false" scripts/script.liq
export LIQ_AUTO_INSTALL_PACKAGES=true
run "true" scripts/script.liq
ls scripts
