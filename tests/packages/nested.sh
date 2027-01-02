#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

commit_package inner v1 "hello from inner"
git init -q outer
printf '%%package "git:file://%s/inner#%s"\ndef outer() = hello() end\n' "$work" "$(commit_of inner)" > outer/main.liq
git -C outer add .
git -C outer commit -q -m outer
printf '%%package "git:file://%s/outer#%s"\nouter()\n' "$work" "$(commit_of outer)" > script.liq

run "install" --install-packages script.liq
installed
run "run" script.liq
rm -rf liq_packages
run "add" --add-package "git:file://$work/outer"
installed

# Scripts starting together all get complete packages.
rm -rf liq_packages
for n in 1 2 3 4; do
  liquidsoap --no-cache --auto-install-packages script.liq > "$n.log" 2>&1 < /dev/null || true &
done
wait
echo "== together"
cat ./?.log | grep "hello from inner"
installed
