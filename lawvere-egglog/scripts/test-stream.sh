#!/usr/bin/env bash
# scripts/test-stream.sh: a run stopped before its end has printed every line it decided.
# lawvere prove and lawvere certify on examples/lang/append.lw, with egglog replaced by a stand-in
# that runs the real one but, on the first theory of append-assoc (the file's second statement),
# waits to be stopped. Once it waits, the run's whole session is killed with SIGKILL, as a memory
# cap kills it, so that nothing buffered is written at exit; its standard output must then be
# exactly the pinned first line, append-nil's, the times left out, and its standard error empty
# (test-prove.sh checks the completed runs against all the pins).
# egglog is found through LAWVERE_EGGLOG, or at .tools/egglog/bin/egglog. Build first: lake build.
set -u
root="$(cd "$(dirname "$0")/.." && pwd)"
cd "$root" || exit 2
egglog="${LAWVERE_EGGLOG:-$root/.tools/egglog/bin/egglog}"
bin="$root/.lake/build/bin/lawvere"
[ -x "$bin" ] || { echo "no $bin: run lake build first"; exit 2; }
[ -x "$egglog" ] || { echo "no egglog at $egglog: set LAWVERE_EGGLOG"; exit 2; }
work="$(mktemp -d "${TMPDIR:-/tmp}/lawvere-stream.XXXXXX")"
# each run is a session of its own, killed whole on every exit: egglog's timeout is a process
# group of its own, which lawvere's death does not stop
sessions=()
trap 'for s in "${sessions[@]}"; do pkill -KILL -s "$s"; done; rm -rf "$work"' EXIT
# egglog reads its theory on standard input, from the file lawvere wrote
cat > "$work/egglog" <<'EOF'
#!/usr/bin/env bash
case "$(readlink /proc/$$/fd/0)" in
  */append-assoc.*) touch "$STREAM_WAITING"; exec sleep 300 ;;
esac
exec "$STREAM_EGGLOG" "$@"
EOF
chmod +x "$work/egglog"
head -1 examples/lang/expected/append.txt > "$work/expected.txt"
status=0
stopped() { # NAME ARGS...: lawvere ARGS, killed once the stand-in waits; its output compared
  local name="$1"; shift
  local waiting="$work/$name.waiting"
  # (its temporary directory in the scratch, which the kill leaves behind)
  mkdir "$work/$name.tmp"
  # (a background job of a script leads no process group, so setsid runs in place: the pid is the session)
  TMPDIR="$work/$name.tmp" STREAM_WAITING="$waiting" STREAM_EGGLOG="$egglog" LAWVERE_EGGLOG="$work/egglog" \
    setsid "$bin" "$@" > "$work/$name.out" 2> "$work/$name.err" &
  local pid=$!
  sessions+=("$pid")
  for _ in $(seq 600); do
    { [ -e "$waiting" ] || ! kill -0 "$pid" 2>/dev/null; } && break
    sleep 0.1
  done
  pkill -KILL -s "$pid"
  wait "$pid" 2>/dev/null
  if [ ! -e "$waiting" ]; then
    echo "FAIL  $name: the run did not reach append-assoc"; status=1; return
  fi
  sed -E 's/[0-9]+ ms/_ ms/g' "$work/$name.out" > "$work/$name.txt"
  if diff -u "$work/expected.txt" "$work/$name.txt" && [ ! -s "$work/$name.err" ]; then
    echo "ok    $name: the line decided before it was killed"
  else
    echo "FAIL  $name"; cat "$work/$name.err"; status=1
  fi
}
stopped prove prove examples/lang/append.lw
stopped certify certify --keep "$work/certify" examples/lang/append.lw
exit "$status"
