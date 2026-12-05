#!/bin/bash
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Capture C files whose names need quoting, from a clang command line (driver/), from the
# "arguments" of a compilation database (cdb/), and from a response file that infer rewrites
# because it holds a flag infer filters out (argfile/). Infer passes each of them to clang in a
# response file of its own. Then capture response files that infer passes on as they are (xclang/,
# nested/, bom/, flagvalue/, emptyvalue/, linkerbom/, nestedbom/) or rewrites (apostrophe/): the
# reports must be those of the compilation clang does with the original arguments.
#
#   capture.sh INFER_BIN RESULTS_DIR

set -e -o pipefail -u

INFER_BIN=$1
RESULTS_DIR=$2
ROOT=$PWD

# [write_source file function [line]] writes [line] then [function], which dereferences null, to
# [file]
write_source() {
  printf '#include <stdlib.h>\n%s\nvoid %s() {\n  int* s = NULL;\n  *s = 42;\n}\n' "${3:-}" "$2" \
    > "$1"
}

# [write_gated_source dir condition] writes dir/a.c, whose reports say whether [condition] holds
# for the compilation clang does
write_gated_source() {
  cat > "$1/a.c" <<EOF
#include <stdlib.h>
#include "header.h"

#if $2
void $1_compiled_bad() {
  int* s = NULL;
  *s = 42;
}
#else
// not compiled with the original arguments
void $1_not_compiled_bad() {
  int* s = NULL;
  *s = 42;
}
#endif

void $1_control_bad() {
  int* s = NULL;
  *s = 42;
}

int $1_ok() {
  int x = 1;
  int* s = &x;
  return *s;
}
EOF
  mkdir "$1/good" "$1/backup"
  printf '#define REAL_BRANCH 1\n' > "$1/good/header.h"
  printf '/* fallback configuration */\n' > "$1/backup/header.h"
}

DIRS="driver cdb argfile xclang nested bom flagvalue emptyvalue linkerbom nestedbom apostrophe"
# shellcheck disable=SC2086
rm -rf $DIRS
# shellcheck disable=SC2086
mkdir $DIRS
for dir in driver cdb; do
  write_source "$dir/back\\a.c" "${dir}_backslash_bad"
  write_source "$dir/double\"a.c" "${dir}_double_quote_bad"
  write_source "$dir/single'back\\a.c" "${dir}_single_quote_backslash_bad"
done
sed -e "s#%pwd%#$ROOT#g" compile_commands.json.in > compile_commands.json
# the escapes in args.txt have to mean the same once infer has rewritten it
write_source 'argfile/back\a.c' argfile_backslash_bad 'const char* argfile_name = NAME;'
printf '%s\n' -fno-canonical-system-headers '-DNAME=\"a\"' '"back\\a.c"' > argfile/args.txt
# several arguments per line and an escaped -Xclang, which applies to the argument after the file
write_gated_source xclang 'defined(ONE) && defined(TWO) && defined(THREE)'
printf '%s\n' "-DONE=1 -DTWO=1 '-DTHREE=a b'" '\-Xclang' > xclang/args.txt
# several arguments per line and a nested file whose name has an escaped blank
write_gated_source nested 'defined(ONE) && defined(TWO) && defined(THREE)'
printf '%s\n' '-DONE=1 -DTWO=1' '@nested\ args.txt' > nested/args.txt
printf '%s\n' "'-DTHREE=a b' -Xclang" > 'nested/nested args.txt'
# a UTF-8 byte order mark before the value of the -I in front of the file
write_gated_source bom 'defined(REAL_BRANCH)'
{ printf '\357\273\277'; printf '%s\n' good -Ibackup '\-Xclang'; } > bom/args.txt
# the spelling of a filtered flag as the value of another option
write_gated_source flagvalue 'defined(REAL_BRANCH)'
printf '%s\n' '-Xlinker -fno-canonical-system-headers -DREAL_BRANCH=1 -Ibackup' \
  > flagvalue/args.txt
# an empty quoted argument, which clang drops, after an option infer filters out
write_gated_source emptyvalue 'defined(REAL_BRANCH)'
printf '%s\n' '-mllvm "" -inline-threshold=7 -DREAL_BRANCH=1 -Ibackup' > emptyvalue/args.txt
# a UTF-8 byte order mark before the spelling of a filtered flag that is the value of -Xlinker
write_gated_source linkerbom 'defined(REAL_BRANCH)'
{ printf '\357\273\277'; printf '%s\n' -fno-canonical-system-headers -DREAL_BRANCH=1; } \
  > linkerbom/args.txt
# a UTF-8 byte order mark before a nested file that ends with -Xclang
write_gated_source nestedbom 'defined(ONE) && defined(REAL_BRANCH)'
{ printf '\357\273\277'; printf '%s\n' @flags.rsp; } > nestedbom/args.txt
printf '%s\n' '-DONE=1 -DREAL_BRANCH=1' -Xclang > nestedbom/flags.rsp
# escaped quotes in a line that infer copies once it has removed a filtered option and its value
write_gated_source apostrophe 'defined(REAL_BRANCH)'
printf '%s\n' -mllvm -inline-threshold=7 "-Wl,one\\' -DREAL_BRANCH=1 -Wl,three\\'" \
  > apostrophe/args.txt

rm -rf "$RESULTS_DIR"
capture() {  # capture DIR CLANG_ARGS...
  local dir=$1
  shift
  (cd "$dir" &&
    "$INFER_BIN" capture --continue --project-root "$ROOT" --results-dir "$RESULTS_DIR" -- \
      clang "$@")
}
capture driver -c 'back\a.c' 'double"a.c' "single'back\\a.c"
capture argfile -c @args.txt
"$INFER_BIN" capture --continue --project-root "$ROOT" --results-dir "$RESULTS_DIR" \
  --compilation-database compile_commands.json
capture xclang -Igood -c a.c @args.txt -detailed-preprocessing-record
capture nested -Igood -c a.c @args.txt -detailed-preprocessing-record
capture bom -c a.c -I @args.txt -detailed-preprocessing-record
capture flagvalue -c a.c @args.txt
capture emptyvalue -c a.c @args.txt
capture linkerbom -Ibackup -c a.c -Xlinker @args.txt
capture nestedbom -Ibackup -c a.c @args.txt -detailed-preprocessing-record
capture apostrophe -Ibackup -c a.c @args.txt
"$INFER_BIN" analyze --project-root "$ROOT" --results-dir "$RESULTS_DIR" --dump-duplicate-symbols
