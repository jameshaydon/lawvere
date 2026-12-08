#!/usr/bin/env bash
# scripts/test-certify-all.sh [JOBS]: lawvere certify --no-samples on every file directly under examples/lang (JOBS
# files at once, 4 by default), then the check against the pins (scripts/certify-pins.py): every
# statement pinned `proved` or `admitted (owes …)` in examples/lang/expected/*.no-samples.txt has
# an accepted certificate (certify's line `statement NAME: certified`), or is listed with its
# reason in examples/lang/certify/uncertified.txt. A listed statement that is certified, or that
# no pin names, fails the check too, and so does a certify run that ends other than 0 or 1.
#
# egglog is found through LAWVERE_EGGLOG, or at .tools/egglog/bin/egglog. Build first: lake build.
# The run needs a time and a memory limit from outside: about an hour, and Lean checks large files.
set -u
root="$(cd "$(dirname "$0")/.." && pwd)"
cd "$root" || exit 2
export LAWVERE_EGGLOG="${LAWVERE_EGGLOG:-$root/.tools/egglog/bin/egglog}"
bin="$root/.lake/build/bin/lawvere"
[ -x "$bin" ] || { echo "no $bin: run lake build first"; exit 2; }
[ -x "$LAWVERE_EGGLOG" ] || { echo "no egglog at $LAWVERE_EGGLOG: set LAWVERE_EGGLOG"; exit 2; }
jobs="${1:-4}"
work="$(mktemp -d "${TMPDIR:-/tmp}/lawvere-certify-all.XXXXXX")"
[ -n "${KEEP_WORK:-}" ] && echo "work: $work" || trap 'rm -rf "$work"' EXIT
start=$(date +%s)
# one file: its output, and how certify ended (0: every statement certified; 1: some not)
one() {
  local path="$1" f
  f="$(basename "$path" .lw)"
  timeout 3000 "$bin" certify --no-samples --keep "$work/$f" "$path" > "$work/$f.txt" 2>&1
  echo $? > "$work/$f.exit"
}
export -f one
export bin work
printf '%s\n' examples/lang/*.lw | xargs -P "$jobs" -I{} bash -c 'one "$1"' _ {}
echo "certify on $(ls examples/lang/*.lw | wc -l) files: $(( $(date +%s) - start )) s"
python3 scripts/certify-pins.py examples/lang/expected examples/lang/certify/uncertified.txt "$work"
