#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

mkdir a b
printf '%%package "b"\n' > a/main.liq
printf '%%package "a"\n' > b/main.liq
echo '{"packages": {"b": "file:'"$work"'/b"}}' > a/liq_pkg.json
echo '{"packages": {"a": "file:'"$work"'/a"}}' > b/liq_pkg.json
printf '%%package "file:%s/a"\n' "$work" > script.liq
run "two packages" --install-packages script.liq

printf '%%package "file:%s/a"\n' "$work" > a/main.liq
run "one package" --install-packages script.liq
