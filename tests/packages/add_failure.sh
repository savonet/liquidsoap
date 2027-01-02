#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

# A new version that cannot be used leaves the previous one in place.
commit_package up v1 "hello v1"
git -C up checkout -q -B main
run "add" --add-package up "git:file://$work/up#branch=main"
cp liq_pkg.json before_pkg.json
cp liq_lock.json before_lock.json
echo '{"liquidsoap": {"min": "99"}}' > up/liq_pkg.json
commit up v2
run "add again" --add-package up "git:file://$work/up#branch=main"
cmp liq_pkg.json before_pkg.json
cmp liq_lock.json before_lock.json
printf '%%package "up"\nhello()\n' > script.liq
run "run" script.liq

mkdir new
cd new || exit 1
run "first package" --add-package up "git:file://$work/up#branch=main"
ls
