#!/bin/sh
# Launch ONLY after explicit approval of the prompting and live-run scope.
set -eu
if [ "$#" -lt 1 ] || [ "$#" -gt 2 ]; then
  echo "Usage: sh inst/run/launch-line-arms.sh all|pilot|full [PILOT_DIR]" >&2
  exit 2
fi
case "$1" in
  all|pilot) [ "$#" -eq 1 ] || exit 2 ;;
  full) [ "$#" -eq 2 ] && [ -f "$2/config.json" ] || exit 2 ;;
  *) exit 2 ;;
esac
test -f inst/run/run-line-arms.R
test "$(uname -s)" = Darwin
command -v caffeinate >/dev/null
rscript=${R_SCRIPT:-$(command -v Rscript)}
root="$(pwd)/inst/run/logs-line-arms/$(date +%Y%m%d-%H%M%S)-$1"
test ! -e "$root"
mkdir -p "$root"
phase="$root/$1"
if [ "$1" = all ]; then phase="$root"; fi
if [ "$#" -eq 2 ]; then
  set -- "$1" "$phase" "$2"
else
  set -- "$1" "$phase"
fi
nohup sh -c '
  root=$1
  shift
  caffeinate -is "$@"
  code=$?
  printf "%s\n" "$code" >"$root/exit-status"
  exit "$code"
' line-arms-monitor "$root" "$rscript" inst/run/line-arms-worker.R "$@" \
  >"$root/stdout.log" 2>&1 </dev/null &
echo "$!" >"$root/launcher.pid"
echo "Launch requested: $root"
echo "Verify worker.pid, status.json and the caffeinate assertion before calling it started."
echo "Monitor: tail -f '$root/stdout.log'"
