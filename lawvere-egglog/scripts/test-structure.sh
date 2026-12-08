#!/usr/bin/env bash
# scripts/test-structure.sh [--update] [--keep DIR]: replays the examples of free models under
# examples/lang/structure/ (a subdirectory test-prove.sh does not sweep): lawvere prove on each
# file, with samples first and with --no-samples, every line compared with the pinned files in
# examples/lang/structure/expected/, the times left out; lawvere run on each file that is not a
# control, plainly and with --using for each projection it declares, also pinned. Then the controls: in a file named
# *-controls.lw no statement may be proved and no model admitted but those the file proves of
# the true part it repeats (listed below), every statement not proved must say the search
# saturated (not a limit), and what uses a model not admitted must not be run. In every file,
# nothing may rest on an admission (but in the regression files, regress-*.lw, which may admit
# on purpose), and only what is about the cons lists may be proved by induction. --keep DIR leaves each run's theories
# in DIR/<file>[.no-samples]. Give the run a time and a memory limit from outside.
# egglog is found through LAWVERE_EGGLOG, or at .tools/egglog/bin/egglog. Build first: lake build.
set -u
root="$(cd "$(dirname "$0")/.." && pwd)"
cd "$root" || exit 2
export LAWVERE_EGGLOG="${LAWVERE_EGGLOG:-$root/.tools/egglog/bin/egglog}"
bin="$root/.lake/build/bin/lawvere"
[ -x "$bin" ] || { echo "no $bin: run lake build first"; exit 2; }
[ -x "$LAWVERE_EGGLOG" ] || { echo "no egglog at $LAWVERE_EGGLOG: set LAWVERE_EGGLOG"; exit 2; }
dir=examples/lang/structure
expected=$dir/expected
actual="$(mktemp -d -t lawvere-structure.XXXXXX)"
trap 'rm -rf "$actual"' EXIT
update=no
keep=""
while [ $# -gt 0 ]; do
  case "$1" in
    --update) update=yes ;;
    --keep) keep="$2"; shift ;;
  esac
  shift
done
# What a controls file repeats of its true part, which it may prove and admit.
true_part='^(Op: admitted|rev: admitted|rev-rev: proved|read: admitted|Elem.append-m: proved|Elem.rrev-rev: proved|Cayley: admitted|Seq.accumulate: proved|acc-rev: proved|Elem.racc-macc: proved|Elem.arev-rev: proved)'
# What may be proved by induction: what is about the cons lists.
induction_ok='^(read: admitted|Cons: admitted|Elem\.(append-m|rrev-rev|racc-macc): proved)'
status=0
run() { # NAME ARGS...: one run, its lines with the times left out
  local name="$1"; shift
  local k=()
  [ -n "$keep" ] && { mkdir -p "$keep/$name"; k=(--keep "$keep/$name"); }
  "$bin" prove "${k[@]}" "$@" 2>&1 | sed -E 's/[0-9]+ ms/_ ms/g' > "$actual/$name.txt"
  if [ "$update" = yes ]; then
    mkdir -p "$expected" && cp "$actual/$name.txt" "$expected/$name.txt"
  elif diff -u "$expected/$name.txt" "$actual/$name.txt"; then
    echo "ok    $name ($(wc -l < "$actual/$name.txt") lines)"
  else
    echo "FAIL  $name"; status=1
  fi
}
for path in "$dir"/*.lw; do
  f=$(basename "$path" .lw)
  run "$f" "$path"
  run "$f.no-samples" --no-samples "$path"
done
# lawvere run: the values asked for, directly and through each projection of the file
runs() { # NAME ARGS...: one run of lawvere run, compared or pinned
  local name="$1"; shift
  "$bin" run "$@" > "$actual/$name.out" 2>&1
  if [ "$update" = yes ]; then cp "$actual/$name.out" "$expected/$name.out"
  elif diff -u "$expected/$name.out" "$actual/$name.out"; then echo "ok    $name"
  else echo "FAIL  $name"; status=1; fi
}
for path in "$dir"/*.lw; do
  f=$(basename "$path" .lw)
  case "$f" in *-controls*) continue ;; esac
  runs "$f.run" "$path"
  for p in $(sed -nE 's/^ *\(project ([^ ]+) .*/\1/p' "$path"); do runs "$f.run-using-$p" --using "$p" "$path"; done
done
for out in "$actual"/*.txt; do
  name=$(basename "$out" .txt)
  # nothing rests on an admission; induction only on the side of the representation (the
  # squares of the cons-list programs, the reading map's specification, the cons lists' laws)
  # (a regress-* file may admit on purpose; its pins are its check)
  if [[ "$name" != regress-* ]] && grep -E ': (proved|admitted \(owes)' "$out" | grep -q 'with the admitted'; then
    echo "FAIL  $name: a statement proved with an admission"; status=1
  fi
  if grep -E ': (proved|admitted \(owes)' "$out" | grep 'by induction' | grep -vqE "$induction_ok"; then
    echo "FAIL  $name: a statement about the free model proved by induction"; status=1
  fi
  if grep -qE '^no verdict|: no verdict' "$out"; then echo "FAIL  $name: a run gave no verdict"; status=1; fi
  case "$name" in
    *-controls*)
      if grep -E ': proved|: admitted \(owes' "$out" | grep -vqE "$true_part"; then
        echo "FAIL  $name: a control is proved or admitted"; status=1
      fi
      if grep -E ': not (proved|admitted) \(' "$out" | grep -vq 'the search saturated'; then
        echo "FAIL  $name: a control's search stopped at a limit, not saturated"; status=1
      fi ;;
  esac
done
exit "$status"
