#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

# A package is the last value of its main.liq, and nothing else is visible.
mkdir foo1 foo2 a
for version in 1 2; do
  cat > foo$version/main.liq << S
hidden = "foo v$version"
let foo = ()
def foo.version() =
  print(hidden)
end
foo
S
done
echo '{"packages": {"foo": "file:../foo1"}}' > a/liq_pkg.json
cat > a/main.liq << 'S'
%package "foo"
let a = ()
def a.run() =
  foo.version()
end
def a.same(x) =
  x
end
a
S
echo '{"packages": {"foo": "file:foo2", "old_foo": "file:foo1", "a": "file:a"}}' > liq_pkg.json

cat > uses << 'S'
foo.version()
a.run()
print(a.same("polymorphic"))
print(a.same(1))
S
{ printf '%%package "foo"\n%%package "a"\n' && cat uses; } > script.liq
run "foo first" script.liq
{ printf '%%package "a"\n%%package "foo"\n' && cat uses; } > script.liq
run "a first" script.liq
printf '%%package "foo"\n%%package "old_foo"\nfoo.version()\nold_foo.version()\n' > script.liq
run "two versions in one script" script.liq
printf '%%package "a"\nfoo.version()\n' > script.liq
run "foo of a is not visible" script.liq
printf '%%package "foo"\nprint(hidden)\n' > script.liq
run "other definitions are not visible" script.liq
printf 'hidden = "script"\n%%package "foo"\nprint(hidden)\nprint(path.basename(liquidsoap.script.path ?? "none"))\n' > script.liq
run "and replace nothing" script.liq

echo 'foo = 1' > foo2/main.liq
run "no value" script.liq
echo > foo2/main.liq
run "empty" script.liq
