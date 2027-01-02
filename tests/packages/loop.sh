#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

mkdir a b
printf '%%package "b"\nb\n' > a/main.liq
printf '%%package "a"\na\n' > b/main.liq
echo '{"packages": {"b": "file:../b"}}' > a/liq_pkg.json
echo '{"packages": {"a": "file:'"$work"'/a"}}' > b/liq_pkg.json
write_script a file:a
run "two packages" --install-packages script.liq

printf '%%package "a"\na\n' > a/main.liq
echo '{"packages": {"a": "file:."}}' > a/liq_pkg.json
run "one package" --install-packages script.liq
