#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

names="PLAIN DOUBLE SINGLE EXPORTED COMMENTED EMPTY UNEXPANDED SHELL_WINS TWICE ESCAPED LINES ONLY_COMMENT HASH UNTERMINATED"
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
ESCAPED="a\"b\\c\nd"
LINES="line1
NOT_A_VARIABLE=line2"
ONLY_COMMENT= # comment
HASH=#secret
UNTERMINATED="open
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
if [ "$1" != nested ]; then
  printf '%%package "nested"\n()\n' >> "$2/main.liq"
  echo '{"packages": {"nested": "env:nested"}}' > "$2/liq_pkg.json"
fi
echo 'NESTED=nested' > "$2/.env"
echo "{\"url\": \"env:$1\"}"
S
chmod +x bin/*
export PATH="$work/bin:$PATH"
(cd scripts && write_script outer env:outer)
run "install" --install-packages scripts/script.liq
run "run" scripts/script.liq

cd scripts || exit 1
run "add" --add-package added env:added
run "add without the file" --no-dotenv --add-package bare env:bare
grep -h bare "$store"/*/main.liq
echo '%package "added"' > script.liq
run "run" script.liq

cd ..
mkdir directory
mkdir directory/.env
echo 'print("started")' > directory/script.liq
run "directory" directory/script.liq

mkdir mark
printf '\357\273\277MARKED=value\n' > mark/.env
echo 'print(environment.get("MARKED"))' > mark/script.liq
run "byte order mark" mark/script.liq

mkdir restart
echo VALUE=old > restart/.env
cat > restart/script.liq << 'S'
value = environment.get("VALUE")
file.write(data="#{value}\n", append=true, "restart/values")
if value == "old" then
  file.write(data="VALUE=new", "restart/.env")
  output.dummy(blank())
  thread.run(delay=0.1, restart)
end
S
liquidsoap --no-cache restart/script.liq > /dev/null 2>&1 < /dev/null || true
echo "-- restart"
cat restart/values
