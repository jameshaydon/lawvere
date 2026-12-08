#!/usr/bin/env bash
# scripts/test-formal.sh [--update] [--keep DIR]: replays the examples of the formal kernel under
# examples/lang/formal/, compared with the pinned files in
# examples/lang/formal/expected/, the times left out: lawvere check on reverse.lw, and on each file of
# refused/ its first error line (the check must fail); lawvere prove on every file (check and prove with
# --formal when the file declares no functor), and on reverse.lw under the bounds --rounds 2 and --rounds 6. Then: in a file
# named *-controls.lw no statement may be proved and no model admitted but those of the true part it
# repeats (listed below), and every statement not proved or admitted must say the search saturated (not
# a limit); in every file no line may say by induction or with the admitted, and every run must give a
# verdict. Last, a run stopped before its end has printed every line it decided: lawvere prove on
# reverse.lw with egglog replaced by a stand-in that waits on rev-rev's theory, the run's session then
# killed with SIGKILL, must have printed exactly the pinned lines before rev-rev (as test-stream.sh).
# --keep DIR leaves each run's theories in DIR/<name>. Give the run a time and a memory limit from outside.
# egglog is found through LAWVERE_EGGLOG, or at .tools/egglog/bin/egglog. Build first: lake build.
set -u
root="$(cd "$(dirname "$0")/.." && pwd)"
cd "$root" || exit 2
export LAWVERE_EGGLOG="${LAWVERE_EGGLOG:-$root/.tools/egglog/bin/egglog}"
bin="$root/.lake/build/bin/lawvere"
[ -x "$bin" ] || { echo "no $bin: run lake build first"; exit 2; }
[ -x "$LAWVERE_EGGLOG" ] || { echo "no egglog at $LAWVERE_EGGLOG: set LAWVERE_EGGLOG"; exit 2; }
dir=examples/lang/formal
expected=$dir/expected
actual="$(mktemp -d "${TMPDIR:-/tmp}/lawvere-formal.XXXXXX")"
sessions=()
trap 'for s in "${sessions[@]}"; do pkill -KILL -s "$s"; done; rm -rf "$actual"' EXIT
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
true_part='^(Op: admitted|op-op: proved|rev-rev: proved|rev-rev-list: proved|swap: proved|oo: proved)'
status=0
compare() { # NAME: the actual file against the pinned one, or pinned
  local name="$1"
  if [ "$update" = yes ]; then
    mkdir -p "$expected" && cp "$actual/$name.txt" "$expected/$name.txt"
  elif diff -u "$expected/$name.txt" "$actual/$name.txt"; then
    echo "ok    $name ($(wc -l < "$actual/$name.txt") lines)"
  else
    echo "FAIL  $name"; status=1
  fi
}
prove() { # NAME ARGS...: one run of lawvere prove, its lines with the times left out
  local name="$1"; shift
  local k=()
  [ -n "$keep" ] && { mkdir -p "$keep/$name"; k=(--keep "$keep/$name"); }
  "$bin" prove "${k[@]}" "$@" 2>&1 | sed -E 's/[0-9]+ ms/_ ms/g' > "$actual/$name.txt"
  compare "$name"
}
# lawvere check: the report of the running example, and each refusal's first line
"$bin" check "$dir/reverse.lw" > "$actual/reverse.check.txt" 2>&1
compare reverse.check
for path in "$dir"/refused/*.lw; do
  f=$(basename "$path" .lw)
  formal=(); grep -q '^(functor ' "$path" || formal=(--formal)
  if "$bin" check "${formal[@]}" "$path" > "$actual/refused.$f.all" 2>&1; then
    echo "FAIL  refused/$f: the check passed"; status=1
  fi
  head -1 "$actual/refused.$f.all" > "$actual/refused.$f.txt"
  compare "refused.$f"
done
for path in "$dir"/*.lw; do
  f=$(basename "$path" .lw)
  if grep -q '^(functor ' "$path"; then prove "$f" "$path"; else prove "$f" --formal "$path"; fi
done
prove reverse.rounds-2 --rounds 2 "$dir/reverse.lw"
prove reverse.rounds-6 --rounds 6 "$dir/reverse.lw"
for out in "$actual"/*.txt; do
  name=$(basename "$out" .txt)
  case "$name" in *.check|refused.*) continue ;; esac
  if grep -qE 'by induction|with the admitted' "$out"; then
    echo "FAIL  $name: a line says by induction or with the admitted"; status=1
  fi
  if grep -qE '^no verdict|: no verdict|no verdict:' "$out"; then echo "FAIL  $name: a run gave no verdict"; status=1; fi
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
# A run stopped before its end: the lines decided before rev-rev, and nothing else.
cat > "$actual/egglog" <<'EOF'
#!/usr/bin/env bash
case "$(readlink /proc/$$/fd/0)" in
  */rev-rev.egg) touch "$STREAM_WAITING"; exec sleep 300 ;;
esac
exec "$STREAM_EGGLOG" "$@"
EOF
chmod +x "$actual/egglog"
sed -n '1,/^rev-rev:/p' "$expected/reverse.txt" | sed '$d' > "$actual/stopped.expected"
waiting="$actual/stopped.waiting"
mkdir "$actual/stopped.tmp"
TMPDIR="$actual/stopped.tmp" STREAM_WAITING="$waiting" STREAM_EGGLOG="$LAWVERE_EGGLOG" LAWVERE_EGGLOG="$actual/egglog" \
  setsid "$bin" prove "$dir/reverse.lw" > "$actual/stopped.out" 2> "$actual/stopped.err" &
pid=$!
sessions+=("$pid")
for _ in $(seq 600); do
  { [ -e "$waiting" ] || ! kill -0 "$pid" 2>/dev/null; } && break
  sleep 0.1
done
pkill -KILL -s "$pid"
wait "$pid" 2>/dev/null
sed -E 's/[0-9]+ ms/_ ms/g' "$actual/stopped.out" > "$actual/stopped.lines"
if [ ! -e "$waiting" ]; then
  echo "FAIL  stopped: the run did not reach rev-rev"; status=1
elif diff -u "$actual/stopped.expected" "$actual/stopped.lines" && [ ! -s "$actual/stopped.err" ]; then
  echo "ok    stopped: the lines decided before it was killed"
else
  echo "FAIL  stopped"; cat "$actual/stopped.err"; status=1
fi
exit "$status"
