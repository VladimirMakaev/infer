#!/bin/bash
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Capture C files whose names need quoting, from a clang command line (driver/) and from the
# "arguments" of a compilation database (cdb/). Infer passes both to clang in a response file.
#
#   capture.sh INFER_BIN RESULTS_DIR

set -e -o pipefail -u

INFER_BIN=$1
RESULTS_DIR=$2
ROOT=$PWD

# [write_source dir file function] writes [function], which dereferences null, to [dir/file]
write_source() {
  printf '#include <stdlib.h>\n\nvoid %s() {\n  int* s = NULL;\n  *s = 42;\n}\n' "$3" > "$1/$2"
}

for dir in driver cdb; do
  rm -rf "$dir"
  mkdir "$dir"
  write_source "$dir" 'back\a.c' "${dir}_backslash_bad"
  write_source "$dir" 'double"a.c' "${dir}_double_quote_bad"
  write_source "$dir" "single'back\\a.c" "${dir}_single_quote_backslash_bad"
done
sed -e "s#%pwd%#$ROOT#g" compile_commands.json.in > compile_commands.json

rm -rf "$RESULTS_DIR"
(cd driver &&
  "$INFER_BIN" capture --project-root "$ROOT" --results-dir "$RESULTS_DIR" -- \
    clang -c 'back\a.c' 'double"a.c' "single'back\\a.c")
"$INFER_BIN" capture --continue --project-root "$ROOT" --results-dir "$RESULTS_DIR" \
  --compilation-database compile_commands.json
"$INFER_BIN" analyze --project-root "$ROOT" --results-dir "$RESULTS_DIR" --dump-duplicate-symbols
