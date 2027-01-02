#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

# A script in the directory of a package has its own packages.
mkdir -p package/examples other
echo 'print("other")' > other/main.liq
echo '"package"' > package/main.liq
echo 'print("extra")' > package/extra.liq
echo '{"packages": {"package": "file:'"$work"'/package", "other": "file:../../other"}}' > package/examples/liq_pkg.json
printf '%%package "other"\n%%package "package"\nother\nprint(package)\n' > package/examples/script.liq
run "absolute path" "$work/package/examples/script.liq"
run "relative path" package/examples/script.liq

# So does one that includes a file of a package, in any order.
echo '{"packages": {"package": "file:package", "other": "file:other"}}' > liq_pkg.json
echo '%package "other"' > package/extra.liq
printf '%%include "package/extra.liq"\n%%package "package"\nother\nprint(package)\n' > script.liq
run "include first" script.liq
printf '%%package "package"\n%%include "package/extra.liq"\nother\nprint(package)\n' > script.liq
run "package first" script.liq

# A file that a package includes uses the packages of the package.
mkdir package/lib
printf '%%include "lib/value.liq"\nvalue\n' > package/main.liq
printf '%%package "inner"\nvalue = inner\n' > package/lib/value.liq
echo '{"packages": {"inner": "file:inner"}}' > package/liq_pkg.json
mkdir package/inner
echo '"inner"' > package/inner/main.liq
printf '%%package "package"\nprint(package)\n' > script.liq
run "included by a package" script.liq

# A link does not hide a loop.
ln -s . package/link
echo '{"packages": {"inner": "file:link"}}' > package/liq_pkg.json
run "loop through a link" script.liq
