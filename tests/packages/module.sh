#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

# Packages that define a single module, as the documentation asks. The script
# and the package a use two versions of foo.
mkdir foo1 foo2 a
for version in 1 2; do
  cat > foo$version/main.liq << S
def foo =
  ()
end

let foo.version = fun () -> print("foo v$version")
S
done
echo '{"packages": {"foo": "file:../foo1"}}' > a/liq_pkg.json
cat > a/main.liq << 'S'
def a =
  %package "foo"
  let a = ()
  def a.run() =
    foo.version()
  end
  def a.same(x) =
    x
  end
  a
end
S
echo '{"packages": {"foo": "file:foo2", "a": "file:a"}}' > liq_pkg.json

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
printf '%%package "a"\nfoo.version()\n' > script.liq
run "foo of a is not visible" script.liq
