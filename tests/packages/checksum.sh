#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

# A protocol whose addresses change content.
mkdir bin
cat > bin/liquidsoap-package-sum << 'S'
#!/bin/sh
content=$(cat "$CONTENT")
echo "print(\"$content\")" > "$2/main.liq"
echo "{\"url\": \"sum:$1\", \"checksum\": \"sum of $content\", \"later\": 1}"
S
cat > bin/liquidsoap-package-bad << 'S'
#!/bin/sh
touch "$2/main.liq"
echo "$1"
S
chmod +x bin/*
export PATH="$work/bin:$PATH" CONTENT="$work/content"

echo one > content
run "add" --add-package foo sum:address
cat liq_lock.json
echo '%package "foo"' > script.liq
run "run" script.liq

echo two > content
run "changed, installed" script.liq
rm -rf "$store"
run "changed, auto-install" --auto-install-packages script.liq
run "changed, install" --install-packages script.liq
installed
run "add again" --add-package foo sum:address
run "run" script.liq

# The one of liq_pkg.json applies from the first install.
declare_checksum() {
  echo '{"packages": {"foo": {"src": "sum:address", "checksum": "'"$1"'"}}}' > liq_pkg.json
}
declare_checksum "sum of three"
run "expected, run" script.liq
run "expected, install" --install-packages script.liq
echo three > content
run "expected, install again" --install-packages script.liq
run "run" script.liq
echo four > content
run "add replaces it" --add-package foo sum:address
cat liq_pkg.json
installed

try() {
  run "printed $1" --add-package bad "bad:$1"
}
try 'text'
try '[1]'
try '{"checksum": "1"}'
try '{"url": "other:address"}'
try '{"url": "bad:x", "checksum": 1}'
