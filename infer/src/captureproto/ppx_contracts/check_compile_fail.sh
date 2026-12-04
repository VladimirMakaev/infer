#!/bin/bash
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Each fail/*.ml must fail to type-check (exit code 2) with the text of its "expected:" comment.
# usage: check_compile_fail.sh <ppx driver> <include dir>... -- <fail/*.ml>...

set -u
PPX=$(realpath "$1")
shift
INCLUDES=()
while [ "$1" != "--" ]; do
  INCLUDES+=(-I "$(realpath "$1")")
  shift
done
shift
TMP=$(mktemp -d)
trap 'rm -rf "${TMP:?}"' EXIT
failures=0
for f in "$@"; do
  expected=$(sed -n 's/^(\* expected: \(.*\) \*)$/\1/p' "$f")
  if [ -z "$expected" ]; then
    echo "FAIL $f: no expected: comment"
    failures=$((failures + 1))
    continue
  fi
  cp "$f" "$TMP/"
  out=$(cd "$TMP" && ocamlfind ocamlc -package core "${INCLUDES[@]}" -open Core -open IStdlib \
    -open IStd -open IBase -ppx "$PPX --as-ppx" -c "$(basename "$f")" 2>&1)
  rc=$?
  if [ $rc -ne 2 ]; then
    echo "FAIL $f: exit code $rc, not 2"
    echo "$out"
    failures=$((failures + 1))
  elif ! grep -qF -- "$expected" <<< "$out"; then
    echo "FAIL $f: the error does not say '$expected'"
    echo "$out"
    failures=$((failures + 1))
  else
    echo "ok $f: $expected"
  fi
done
echo "compile-fail checks: $# cases, $failures failures"
[ $failures -eq 0 ]
