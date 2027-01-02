#!/bin/sh
# shellcheck disable=SC1091,SC2016,SC2154

. ./helpers.sh

# Help does not read the .env of the directory it is asked from.
echo 'MANPAGER="x; echo > pwned;"' > .env
unset MANPAGER PAGER
TERM=xterm liquidsoap --no-cache -h print > help 2>&1 < /dev/null
grep -c "^Category" help
ls
