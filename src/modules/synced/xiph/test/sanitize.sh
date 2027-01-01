#!/bin/sh
# Runs the suite with the address and undefined behaviour sanitizers, on Linux.
set -e
cd "$(dirname "$0")/.."

# OCaml calls gcc by name, for the stubs and to link.
bin=$(mktemp -d)
trap 'rm -rf "$bin"' EXIT
cat > "$bin/gcc" << EOF
#!/bin/sh
exec $(command -v gcc) -fsanitize=address,undefined -fno-omit-frame-pointer "\$@"
EOF
chmod +x "$bin/gcc"

PATH="$bin:$PATH" \
  ASAN_OPTIONS=detect_leaks=1:quarantine_size_mb=8 \
  LSAN_OPTIONS=suppressions=$PWD/test/lsan.supp:print_suppressions=0 \
  UBSAN_OPTIONS=halt_on_error=1:print_stacktrace=1 \
  DUNE_CACHE=disabled dune build --root . --build-dir _build_sanitized @xiph_citest
