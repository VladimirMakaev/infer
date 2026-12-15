#!/bin/sh
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# capture_two_units.sh INFER RESULTS_DIR PROJECT_ROOT DIR CHANGE FIRST SECOND
#
# Captures FIRST and SECOND of DIR with one compiler command, so that one infer process translates
# both units one after the other, and runs the shell command CHANGE in DIR between the two: SECOND
# includes the fifo barrier, which holds its compilation until CHANGE has run.

set -u
infer=$1 out=$2 root=$3 dir=$4 change=$5 first=$6 second=$7
cd "$dir" || exit 1
rm -f barrier
mkfifo barrier || exit 1
"$infer" capture --continue --jobs 1 --project-root "$root" -o "$out" -- \
  clang -x c++ -c "$first" "$second" &
capture=$!
# opening the fifo for writing waits until the compiler of SECOND opens it for reading
( exec 3>barrier; sh -c "$change"; echo >&3 ) &
writer=$!
( sleep 120 && kill $writer ) </dev/null >/dev/null 2>&1 &
watchdog=$!
wait $writer
changed=$?
kill $watchdog 2>/dev/null
wait $capture
captured=$?
rm -f barrier
[ $changed -eq 0 ] && [ $captured -eq 0 ]
