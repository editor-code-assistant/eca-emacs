#!/usr/bin/env bash
# Measure the redisplay load of many streaming chats in a child Emacs.
# See the commentary of benchmarks/eca-redisplay-bench.el.
#
# Usage, from anywhere:
#   benchmarks/eca-redisplay-bench.sh
#
# The dependencies (dash, s, f, markdown-mode, compat) must be on
# EMACSLOADPATH, e.g. EMACSLOADPATH="$(eask load-path ...):" or a list
# of package directories ending with ":".
#
# Settings, from the environment:
#   ECA_BENCH_RUNS     runs to report over (3)
#   ECA_BENCH_SECONDS  seconds measured per run (20)
#   ECA_BENCH_WARMUP   seconds streamed before measuring (3)
#   ECA_BENCH_CHATS    chats open (30)
#   ECA_BENCH_BUSY     chats streaming, the first 3 shown (10)
#   ECA_BENCH_OTHER_WINDOWS  windows showing non-chat buffers (0)
#   ECA_BENCH_RATE     notifications per second (60)
#   ECA_BENCH_WRITES   server writes per second (15)
#   ECA_BENCH_LOAD     files or directories of .el files to load after
#                      eca-chat, separated by ":" (e.g. patches to compare)
#   ECA_BENCH_COMPILE  1 to byte-compile the package first
#   ECA_BENCH_WORK     directory for results and temp files (mktemp -d)
#   EMACS              Emacs to run (emacs)
#   DISPLAY            when set and ECA_BENCH_XVFB is not 1, used as is;
#                      otherwise a virtual display is started with Xvfb.
set -euo pipefail

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
emacs="${EMACS:-emacs}"
runs="${ECA_BENCH_RUNS:-3}"
work="${ECA_BENCH_WORK:-$(mktemp -d)}"
mkdir -p "$work"
export TMPDIR="$work"

if [ "${ECA_BENCH_COMPILE:-0}" = 1 ]; then
  "$emacs" -Q --batch -L "$root" \
    --eval '(setq byte-compile-warnings nil)' \
    -f batch-byte-compile "$root"/eca*.el >/dev/null
fi

xvfb_pid=
cleanup() { [ -n "$xvfb_pid" ] && kill "$xvfb_pid" 2>/dev/null || true; }
trap cleanup EXIT
if [ -z "${DISPLAY:-}" ] || [ "${ECA_BENCH_XVFB:-1}" = 1 ]; then
  # Xvfb picks a free display and writes its number once it's ready.
  fifo="$work/xvfb-display"
  rm -f "$fifo"
  mkfifo "$fifo"
  Xvfb -displayfd 3 -screen 0 1920x1080x24 -nolisten tcp \
    3>"$fifo" >/dev/null 2>&1 &
  xvfb_pid=$!
  read -r display_number <"$fifo"
  export DISPLAY=":$display_number"
fi

timeout_secs=$(( ${ECA_BENCH_SECONDS:-20} + ${ECA_BENCH_WARMUP:-3} + 60 ))
results=()
for i in $(seq 1 "$runs"); do
  out="$work/run-$i.eld"
  rm -f "$out"
  # Native code would be compiled in the background during the run.
  ECA_BENCH_OUT="$out" timeout "$timeout_secs" "$emacs" -Q \
    --eval '(setq native-comp-jit-compilation nil)' \
    -L "$root" -l "$root/benchmarks/eca-redisplay-bench.el" \
    -f eca-redisplay-bench-run
  [ -f "$out" ] || { echo "run $i wrote no result" >&2; exit 1; }
  results+=("$out")
done

"$emacs" -Q --batch -L "$root" -l "$root/benchmarks/eca-redisplay-bench.el" \
  -f eca-redisplay-bench-report "${results[@]}"
