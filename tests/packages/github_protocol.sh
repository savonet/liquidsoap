#!/bin/sh
# shellcheck disable=SC1091,SC2154

. ./helpers.sh

# Stands for github.com.
mkdir user
commit_package user/repository.git v1 "hello v1"
cat > gitconfig << C
[url "file://$work/"]
  insteadOf = https://github.com/
C
export GIT_CONFIG_GLOBAL="$work/gitconfig"

run "add" --add-package hello "github:user/repository#tag=v1"
printf '%%package "hello"\nhello()\n' > script.liq
run "run" script.liq
normalize < liq_lock.json
run "directory" --add-package other "github:user/repository#tag=v1&path=lib"
run "not a repository" --add-package other github:user
run "a URL" --add-package other github:https://github.com/user/repository
