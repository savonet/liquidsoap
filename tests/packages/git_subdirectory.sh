#!/bin/sh
# shellcheck disable=SC1091,SC2154

. ./helpers.sh

# Two packages in one repository, the second one in a deeper directory.
commit_package all/one v1 "hello from one"
rm -rf all/one/.git
mkdir -p all/more
git init -q all
echo '%package "one"' > all/more/main.liq
echo '{"packages": {"one": "git:file://'"$work"'/all//one@v1"}}' > all/more/liq_pkg.json
mkdir -p all/deep
mv all/more all/deep/two
commit all v1

run "one" --add-package one "git:file://$work/all//one@v1"
printf '%%package "one"\nhello()\n' > script.liq
run "run" script.liq
ls liq_packages/one
git -C liq_packages/one status --short

run "two" --add-package two "git:file://$work/all//deep/two@v1"
printf '%%package "two"\nhello()\n' > script.liq
run "run" script.liq
normalize < liq_lock.json

rm -rf liq_packages
run "from the lock" --auto-install-packages script.liq

run "root without main.liq" --add-package "git:file://$work/all@v1"
run "no such directory" --add-package "git:file://$work/all//nope@v1" | grep -v '^fatal'
run "outside" --add-package "git:file://$work/all//../all@v1" | grep -v '^fatal'
installed
