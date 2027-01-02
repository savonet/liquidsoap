#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

# The repository of the package is in SHA-1, whatever the user's default is.
commit_package up v1 "hello v1"
export GIT_DEFAULT_HASH=sha256
run "variable" --add-package up "git:file://$work/up#tag=v1"
unset GIT_DEFAULT_HASH
printf '[init]\n  defaultObjectFormat = sha256\n' > gitconfig
export GIT_CONFIG_GLOBAL="$work/gitconfig"
run "configuration" --add-package up "git:file://$work/up#tag=v1"
