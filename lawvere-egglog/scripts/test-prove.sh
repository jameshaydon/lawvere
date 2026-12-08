#!/usr/bin/env bash
# scripts/test-prove.sh [--update]: runs lawvere prove on every file directly under examples/lang, with samples first
# and with --no-samples (every theorem given to the prover), and compares every line with the
# pinned files under examples/lang/expected/, the times left out. --update writes the pinned
# files instead of comparing. The controls are the statements named C…, N…, *-wrong and the like
# (false, or true with a needed lemma withheld): a line saying one is proved fails the script, whatever the pins say; so does a statement
# refuted by a sample and proved without samples. Last, the differential check: about 2,900
# generated statements whose truth the generator knows, none of the false ones to be proved.
# egglog is found through LAWVERE_EGGLOG, or at .tools/egglog/bin/egglog. Build first: lake build.
set -u
root="$(cd "$(dirname "$0")/.." && pwd)"
cd "$root" || exit 2
export LAWVERE_EGGLOG="${LAWVERE_EGGLOG:-$root/.tools/egglog/bin/egglog}"
bin="$root/.lake/build/bin/lawvere"
[ -x "$bin" ] || { echo "no $bin: run lake build first"; exit 2; }
[ -x "$LAWVERE_EGGLOG" ] || { echo "no egglog at $LAWVERE_EGGLOG: set LAWVERE_EGGLOG"; exit 2; }
expected=examples/lang/expected
actual="$(mktemp -d -t lawvere-prove.XXXXXX)"
trap 'rm -rf "$actual"' EXIT
update=no
[ "${1:-}" = "--update" ] && update=yes
status=0
run() { # NAME ARGS...: one run, its lines with the times left out
  local name="$1"; shift
  timeout 900 "$bin" prove "$@" 2>&1 | sed -E 's/[0-9]+ ms/_ ms/g' > "$actual/$name.txt"
  if [ "$update" = yes ]; then
    mkdir -p "$expected" && cp "$actual/$name.txt" "$expected/$name.txt"
  elif diff -u "$expected/$name.txt" "$actual/$name.txt"; then
    echo "ok    $name ($(wc -l < "$actual/$name.txt") lines)"
  else
    echo "FAIL  $name"; status=1
  fi
}
for path in examples/lang/*.lw; do
  f=$(basename "$path" .lw)
  run "$f" "$path"
  run "$f.no-samples" --no-samples "$path"
done
# A statement refuted by a sample and proved without samples (other than from an admission) is
# a false statement proved.
for path in examples/lang/*.lw; do
  f=$(basename "$path" .lw)
  refuted=$(sed -nE 's/^([^:]+): refuted by a sample.*/\1/p' "$actual/$f.txt")
  for name in $refuted; do
    # Proved from an admitted false statement is what admission is for, and the line says so.
    if grep -E "^$name: proved" "$actual/$f.no-samples.txt" | grep -qv "; with the admitted"; then
      echo "FAIL  $f: $name is refuted by a sample and proved without samples"; status=1
    fi
  done
done
# A control proved is the worst failure there can be.
# A control definition admitted, its false obligations proved, is as bad.
if grep -hE '^([A-Za-z0-9]+\.)?(C[0-9-]|N[0-9]|C-)[^:]*: (proved|admitted \(owes)|-wrong: proved|-is-id: proved|-is-left: proved|-swapped: proved' "$actual"/*.txt; then
  echo "FAIL  a control is proved"; status=1
fi
# Generated statements, true and false, with samples and without (scripts/differential-check.py).
[ "$update" = yes ] || python3 scripts/differential-check.py || status=1
exit "$status"
