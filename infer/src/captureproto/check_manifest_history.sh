#!/bin/bash
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Check that the committed capture.manifest is the one at the merge-base with <base-ref> (default
# origin/main) plus appended lines, or that its major was bumped: within a major, no change may
# rewrite the history of the schema. Needs a build of CaptureProtoGen.exe.
#
# usage: check_manifest_history.sh [<base-ref>]

set -euo pipefail

ROOT=$(git rev-parse --show-toplevel)
cd "$ROOT"
MANIFEST=infer/src/captureproto/capture.manifest
PROTOGEN=infer/_build/default/src/captureproto/CaptureProtoGen.exe
BASE=$(git merge-base HEAD "${1:-origin/main}")
OLD=$(mktemp)
trap 'rm -f "$OLD"' EXIT
if ! git show "$BASE:$MANIFEST" > "$OLD" 2> /dev/null; then
  echo "no $MANIFEST at the merge-base $BASE: nothing to check"
  exit 0
fi
CAPTURE_PROTOGEN=history CAPTURE_MANIFEST_BASE="$OLD" CAPTURE_MANIFEST="$MANIFEST" "$PROTOGEN"
