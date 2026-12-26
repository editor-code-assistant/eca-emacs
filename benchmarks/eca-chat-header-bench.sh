#!/usr/bin/env bash
# Measure the header line, mode line and keystroke costs of a chat in a
# child Emacs.  See the commentary of benchmarks/eca-chat-header-bench.el.
#
# Usage, from anywhere:
#   benchmarks/eca-chat-header-bench.sh [BASE-REV]
#
# Without BASE-REV, measure the working tree.  With it, also measure
# BASE-REV (e.g. master) and print both side by side, before and after.
# Each tree is copied to a temporary directory and byte-compiled there.
#
# The dependencies (dash, s, f, markdown-mode, compat, and flycheck for
# the keystroke rows) must be on EMACSLOADPATH, a list of package
# directories ending with ":".
#
# Settings, from the environment:
#   ECA_BENCH_RUNS  runs per tree, the table shows medians (3)
#   ECA_BENCH_WORK  directory for the copies and results (mktemp -d)
#   EMACS           Emacs to run (emacs)
#   DISPLAY         used when set and ECA_BENCH_XVFB is not 1; otherwise
#                   a virtual display is started with Xvfb.
set -euo pipefail

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
emacs="${EMACS:-emacs}"
base="${1:-}"
runs="${ECA_BENCH_RUNS:-3}"
work="${ECA_BENCH_WORK:-$(mktemp -d)}"
mkdir -p "$work"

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

results=()
# measure NAME DIR: byte-compile the package in DIR and benchmark it
# $runs times, adding the result files to results.
measure() {
  local name="$1" dir="$2" i out
  "$emacs" -Q --batch -L "$dir" \
    --eval '(setq byte-compile-warnings nil)' \
    -f batch-byte-compile "$dir"/eca*.el >/dev/null 2>&1
  for i in $(seq 1 "$runs"); do
    out="$work/$name-$i.eld"
    rm -f "$out"
    # Native code would be compiled in the background during the run.
    ECA_BENCH_OUT="$out" timeout 120 "$emacs" -Q \
      --eval '(setq native-comp-jit-compilation nil)' \
      -L "$dir" -l "$root/benchmarks/eca-chat-header-bench.el" \
      -f eca-chat-header-bench-run || true
    [ -f "$out" ] || { echo "$name run $i wrote no result" >&2; exit 1; }
    results+=("$out")
  done
}

if [ -n "$base" ]; then
  rm -rf "$work/before"
  mkdir -p "$work/before"
  git -C "$root" archive "$base" | tar -x -C "$work/before"
  measure before "$work/before"
  results+=("::")
fi
rm -rf "$work/after"
mkdir -p "$work/after"
cp "$root"/*.el "$work/after/"
measure after "$work/after"

"$emacs" -Q --batch -l "$root/benchmarks/eca-chat-header-bench.el" \
  -f eca-chat-header-bench-report "${results[@]}"
