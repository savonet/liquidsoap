#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

# Two scripts share the store, each with its own version.
commit_package up v1 "hello v1"
commit_package up v2 "hello v2"
for version in v1 v2; do
  mkdir $version
  echo '{"packages": {"up": "git:file://'"$work/up#tag=$version"'"}}' > $version/liq_pkg.json
  printf '%%package "up"\nup()\n' > $version/script.liq
  run "install $version" --install-packages $version/script.liq
done
run "run v1" v1/script.liq
run "run v2" v2/script.liq
installed

# Only packages are removed.
touch "$store/mine" cache/script.liq-cache
run "clear the cache" --clear-cache
run "clear" --clear-packages
ls cache cache/packages
run "clear nothing" --clear-packages
run "run v1" v1/script.liq

# Packages also come from the system directory. Disabling the cache has no effect.
umask 077
LIQ_CACHE_USER_DIR="$work/new/system" run "system install" --auto-install-packages v1/script.liq
export LIQ_CACHE_SYSTEM_DIR="$work/new/system" LIQ_CACHE=false
run "system" v1/script.liq
echo "-- readable by others"
find new -type d ! -perm -005
find new -type f ! -perm -004 ! -name .lock
installed
