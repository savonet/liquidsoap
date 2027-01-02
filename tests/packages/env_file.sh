#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

names="PLAIN DOUBLE SINGLE EXPORTED COMMENTED EMPTY UNEXPANDED SHELL_WINS TWICE"
mkdir scripts
cat > scripts/.env << 'S'
# A comment=ignored
not a variable
PLAIN=plain value
DOUBLE="a # b" # comment
SINGLE='it is "quoted"'
  export EXPORTED=exported
COMMENTED=value # comment
EMPTY=
UNEXPANDED=$HOME
SHELL_WINS=file
TWICE=first
TWICE=second
S
export SHELL_WINS=shell
for name in $names; do
  echo "print(\"$name=[#{environment.get(default=\"unset\", \"$name\")}]\")"
done > scripts/script.liq
echo 'print(process.read("echo process: $PLAIN"))' >> scripts/script.liq
run "script" scripts/script.liq
cp scripts/script.liq .
run "no file" script.liq
run "disabled" --no-dotenv scripts/script.liq

# Names are logged, and values are not.
cat > scripts/script.liq << 'S'
settings.log.level := 4
output.dummy(blank())
thread.run(delay=0.1, shutdown)
S
liquidsoap --no-cache scripts/script.liq > log 2>&1 < /dev/null || true
echo "-- log"
sed -n -E 's/.*(\[main:.\] Variables.*)/\1/p' log
grep -c 'plain value' log || true

# The commands of packages get it, and the one of a package is not read.
mkdir bin
cat > bin/liquidsoap-package-env << 'S'
#!/bin/sh
echo "print('$1 installed with [${PLAIN-unset}] [${NESTED-unset}]')" > "$2/main.liq"
[ "$1" = nested ] || echo '%package "env:nested"' >> "$2/main.liq"
echo 'NESTED=nested' > "$2/.env"
echo "$1"
S
chmod +x bin/*
export PATH="$work/bin:$PATH"
echo '%package "env:outer"' > scripts/script.liq
run "install" --install-packages scripts/script.liq
run "run" scripts/script.liq

rm -rf scripts/liq_packages
echo 'LIQ_AUTO_INSTALL_PACKAGES=true' >> scripts/.env
run "auto-install from the file" scripts/script.liq

cd scripts || exit 1
run "add" --add-package env:added
run "add without the file" --no-dotenv --add-package env:bare
grep -h bare liq_packages/.store/*/package/main.liq
echo '%package "env:added"' > script.liq
run "run" script.liq
