#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

mkdir foo
write_script foo file:foo
cat > foo/main.liq << 'S'
%include "included.liq"
hidden = 1
let export variable = 123
def export same(x) =
  x
end
def export add(~n=hidden, x) =
  x + n
end
let export shadowed = "exported"
standalone = "standalone"
let export standalone
polymorphic = fun (x) -> x
let export polymorphic
shadowed = "not exported"
let export module = ()
let export module.nested = "nested"
%ifdef print
let export conditional = "defined"
%endif
%ifndef print
let export conditional = "not defined"
%endif
S
echo 'let export included = "included"' > foo/included.liq
cat >> script.liq << 'S'
print(foo.variable)
print(foo.same("polymorphic"))
print(foo.same(1))
print(foo.add(1))
print(foo.shadowed)
print(foo.standalone)
print(foo.polymorphic("polymorphic"))
print(foo.polymorphic(2))
print(foo.module.nested)
print(foo.conditional)
print(foo.included)
S
run "exports" script.liq
printf '%%package "foo"\nfoo.hidden\n' > script.liq
run "not exported" script.liq

# The last expression is still the value of the package.
cat > foo/main.liq << 'S'
let export version = "1.0"
def start(x) =
  "started #{x}"
end
start
S
printf '%%package "foo"\nprint(foo(1))\nprint(foo.version)\n' > script.liq
run "value and exports" script.liq

# Outside of a package, it is an ordinary definition.
printf 'let export x = 1\nlet export x\ndef export f() = x end\nprint(f())\n' > script.liq
run "in a script" script.liq

# The word is not reserved.
cat > script.liq << 'S'
let export = 1
print(export)
export = 2
print(export)
def export(x) =
  x
end
print(export(3))
let export.field = 4
print(export.field)
let export =
  5
for export = 6 to 6 do print(export) end
def f(~export, x) =
  export
  x
end
print(f(export=6, 7))
S
run "as a name" script.liq
echo "let x" > script.liq
run "no value" script.liq

echo 'x = 1' > foo/main.liq
printf '%%package "foo"\n' > script.liq
run "nothing" script.liq
