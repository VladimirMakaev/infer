#!/bin/bash
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# usage: run.sh INFER_BIN SOURCE OUTPUT
# What infer-out/analysis_failures.json says after analyses that start from the file of an earlier
# run claiming 3 failures, with the exit code and the findings of each analysis.
set -u
INFER=$1
SOURCE=$2
OUTPUT=$3
OPTIONS=(--project-root "$(dirname "$SOURCE")" --keep-going --jobs 2)
SIGNAL=infer-out/analysis_failures.json

print_signal () {
  if [ -d "$SIGNAL" ]; then echo "signal: a directory"
  elif [ -f "$SIGNAL" ]; then cat "$SIGNAL"
  else echo "signal: none"
  fi
}

print_findings () {
  if [ -f infer-out/report.json ]; then echo "report.json: written"; else echo "report.json: none"; fi
  "$INFER" report --issues-tests-fields file,procedure,bug_type --issues-tests findings.txt \
    > /dev/null 2>&1
  cat findings.txt
  rm -f findings.txt
}

# capture SOURCE and leave the file of an earlier run in its place, or make that place a directory
start () {
  rm -rf infer-out
  "$INFER" capture "${OPTIONS[@]}" -- clang -c "$SOURCE" > /dev/null 2>&1
  if [ "$1" = directory ]; then mkdir "$SIGNAL"
  else echo '{"version": 1, "ondemand_procs_failed": 3}' > "$SIGNAL"
  fi
}

analyze () {
  "$INFER" analyze "${OPTIONS[@]}" "$@" > /dev/null 2>&1
  echo "exit code: $?"
}

{
  echo "== an analysis without failures"
  start stale
  analyze
  print_signal
  print_findings

  echo "== nothing to analyze"
  rm -rf infer-out
  "$INFER" report > /dev/null 2>&1
  echo '{"version": 1, "ondemand_procs_failed": 3}' > "$SIGNAL"
  analyze
  print_signal

  echo "== the file cannot be written: the run and its report are unaffected"
  start directory
  analyze
  print_signal
  print_findings

  echo "== the analysis does not complete"
  start stale
  mkdir infer-out/analysis_dependency_graph
  analyze --store-analysis-schedule
  print_signal

  echo "== the cleanup of a Buck analysis keeps the file"
  start stale
  analyze --buck
  print_signal
} > "$OUTPUT"
rm -rf infer-out ./*.o
