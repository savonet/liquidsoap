#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

commit_package up v1 "hello v1"
git init -q empty
echo nothing > empty/README
git -C empty add .
git -C empty commit -q -m empty

try() {
  write_script refused "$2"
  run "$1" --install-packages script.liq 2>&1 |
    sed -e '/^fatal: /d' -e '/^Please make sure/d' -e '/^and the repository/d' -e '/^$/d'
}

try "short commit" "git:file://$work/up#commit=0123456789"
try "unknown commit" "git:file://$work/up#commit=0123456789012345678901234567890123456789"
try "no repository" "git:file://$work/nowhere#commit=$(commit_of up)"
try "git transport running a command" "git:ext::sh://x#commit=$(commit_of up)"
try "no main.liq" "git:file://$work/empty#commit=$(commit_of empty)"
try "SHA-256 commit" "git:file://$work/up#commit=$(printf %064d 0)"
try "no command" "nosuchprotocol:address"
try "address read as an option" "git:--upload-pack=touch"
try "no protocol" "some/file.liq"
try "protocol with a path" "../git:address"
printf '%s\n' '{"packages": {"refused": {"src": "git:\u001b[2J"}}}' > liq_pkg.json
run "control characters in an object" --install-packages script.liq
printf '%s\n' '{"packages": {"refused": "git:\u001b[2J"}}' > liq_pkg.json
run "control characters" --install-packages script.liq
installed
