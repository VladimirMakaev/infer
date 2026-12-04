#!/bin/bash
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Check the capture schema against a protected base commit (on CI: the pull request's base, or the
# commit a push started from):
# - the committed capture.manifest is the base's manifest with the additions of the current
#   descriptors appended, each allowed by the evolution rules (a declared [@pb.was] rename is the one
#   edit in place), or a fresh manifest of a bumped major;
# - no frozen fixture of the base was changed, removed or renamed.
# Needs a build of CaptureProtoGen.exe (make capture_history builds it).
#
# usage: check_manifest_history.sh [<base commit>]   (default: the merge-base with origin/main)

set -euo pipefail

ROOT=$(git rev-parse --show-toplevel)
cd "$ROOT"
DIR=infer/src/captureproto
MANIFEST=$DIR/capture.manifest
FIXTURES=$DIR/fixtures
PROTOGEN=infer/_build/default/src/captureproto/CaptureProtoGen.exe

if [ $# -gt 1 ]; then
  echo "usage: $0 [<base commit>]" >&2
  exit 2
fi
REF=${1:-}
# no base (an empty argument, or the zero commit of a push that created the ref): the merge-base
if [ -z "$REF" ] || [[ "$REF" =~ ^0+$ ]]; then
  REF=$(git merge-base HEAD origin/main)
fi
if ! BASE=$(git rev-parse --verify --quiet "$REF^{commit}"); then
  echo "cannot read the base commit $REF (fetch it first)" >&2
  exit 2
fi
if [ ! -x "$PROTOGEN" ]; then
  echo "no $PROTOGEN: build it first (make capture_history)" >&2
  exit 2
fi

# the frozen fixtures of the base: added files are fine, nothing else
if ! git diff --exit-code --stat --diff-filter=DMR "$BASE" -- "$FIXTURES/"; then
  echo "a frozen fixture of $BASE was changed, removed or renamed" >&2
  exit 1
fi

# a missing manifest at the base (before the codec existed) is not a failed read
LISTED=$(git ls-tree --name-only "$BASE" -- "$MANIFEST")
if [ -z "$LISTED" ]; then
  echo "no $MANIFEST at $BASE: nothing to check"
  exit 0
fi
OLD=$(mktemp)
trap 'rm -f "$OLD"' EXIT
git show "$BASE:$MANIFEST" > "$OLD"

CAPTURE_PROTOGEN=history CAPTURE_VERSION="$DIR/VERSION" CAPTURE_MANIFEST_BASE="$OLD" \
  CAPTURE_MANIFEST="$MANIFEST" "$PROTOGEN"
