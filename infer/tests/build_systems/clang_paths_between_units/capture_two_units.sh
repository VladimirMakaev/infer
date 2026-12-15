#!/bin/sh
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# capture_two_units.sh INFER RESULTS_DIR PROJECT_ROOT DIR CHANGE FIRST SECOND
#
# Captures FIRST and SECOND of DIR with one compiler command, so that one infer process translates
# both units one after the other, and runs the shell command CHANGE in DIR between the two: SECOND
# includes the fifo barrier, which holds its compilation until CHANGE has run. Fails if CHANGE or
# the capture fails, or if the capture has not finished after 300 seconds. Every process started
# here is stopped and waited for, and the fifo is removed, however it ends.

set -u
infer=$1 out=$2 root=$3 dir=$4 change=$5 first=$6 second=$7
limit=300 grace=30
cd "$dir" || exit 1
state=$(mktemp -d) || exit 1
capture= writer= releaser=

# waits up to $1 seconds for the file $2
wait_for() {
  n=0
  while [ ! -f "$2" ]; do
    [ "$n" -ge "$1" ] && return 1
    sleep 1
    n=$((n + 1))
  done
}

stop() {
  # the writer still runs only if the compiler never opened the fifo or CHANGE did not return
  if [ -n "$writer" ] && [ ! -f "$state/change.status" ]; then
    [ -f "$state/change.pid" ] && kill "$(cat "$state/change.pid")" 2>/dev/null
    kill "$writer" 2>/dev/null
  fi
  if [ -n "$capture" ] && [ ! -f "$state/capture.status" ]; then
    # a compiler opening the fifo now reads end of file at once, so it cannot wait there
    ( while :; do : >barrier; done ) 2>/dev/null &
    releaser=$!
    if ! wait_for "$grace" "$state/capture.status"; then
      kill "$(cat "$state/capture.pid")" 2>/dev/null
      wait_for 10 "$state/capture.status" || kill -9 "$(cat "$state/capture.pid")" 2>/dev/null
    fi
  fi
  [ -n "$capture" ] && wait "$capture"
  [ -n "$writer" ] && wait "$writer"
  [ -n "$releaser" ] && kill "$releaser" 2>/dev/null && wait "$releaser"
  rm -f barrier
  rm -rf "$state"
}
trap 'stop; exit 1' HUP INT TERM

rm -f barrier
mkfifo barrier || { rm -rf "$state"; exit 1; }
( "$infer" capture --continue --jobs 1 --project-root "$root" -o "$out" -- \
    clang -x c++ -c "$first" "$second" &
  echo $! >"$state/capture.pid"
  wait $!
  echo $? >"$state/capture.status" ) &
capture=$!
# opening the fifo for writing waits until the compiler of SECOND opens it for reading; the line
# written after CHANGE releases the compiler whatever CHANGE returned (CHANGE does not hold the
# fifo, so the compiler also goes on if this writer is stopped)
( exec 3>barrier
  sh -c "$change" 3>&- &
  echo $! >"$state/change.pid"
  wait $!
  echo $? >"$state/change.status"
  echo >&3 ) &
writer=$!
wait_for "$limit" "$state/capture.status" \
  || echo "capture_two_units.sh: the capture did not finish in $limit seconds" >&2
captured=$(cat "$state/capture.status" 2>/dev/null || echo timeout)
changed=$(cat "$state/change.status" 2>/dev/null || echo 'not run')
stop
[ "$changed" = 0 ] || echo "capture_two_units.sh: the file change returned $changed" >&2
[ "$changed" = 0 ] && [ "$captured" = 0 ]
