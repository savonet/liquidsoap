#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

mkdir bin here
cat > bin/liquidsoap-package-echo << 'S'
#!/bin/sh
echo "echo command: $1" >&2
echo "print(\"$1\")" > "$2/main.liq"
echo "{\"url\": \"echo:$1\"}"
S
cp bin/liquidsoap-package-echo here/liquidsoap-package-here
sed -e 's/echo command/replaced git/' -e 's/echo:/git:/' bin/liquidsoap-package-echo > bin/liquidsoap-package-git
chmod +x bin/* here/*
export PATH="$work/bin:$PATH"

write_script echoed 'echo:some $(touch pwned) address'
run "custom command" --install-packages script.liq
ls
write_script echoed git:anything
run "our command replaced" --install-packages script.liq

# A command is never taken from the current directory.
cd here || exit 1
write_script here here:address
PATH=".::$PATH"
run "relative path" --install-packages script.liq
