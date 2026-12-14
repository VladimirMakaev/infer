#!/bin/bash
# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.
#
# A template argument list that names a specialization whose own list is long is written with
# that specialization's digest, so the cost of a name does not grow with the expanded size of
# what is nested in it. Export DEPTH levels of Pair<L, L>, whose expanded spelling doubles at
# every level, and fail if it takes more CPU time than DEPTH names can justify. The limit is far
# above what the export costs when names are composed and far below what it costs when every
# level is spelled out, so the result does not depend on how busy the machine is.
#
# SHAPE=pair names the deepest level directly. SHAPE=member names a member class template of the
# deepest level's enclosing specialization, Parent<L>::Member<Leaf>, as a template argument: its
# enclosing specialization has to be written by its digest too.
set -u -o pipefail
CLANG=${CLANG:-clang++}
PLUGIN=${PLUGIN:?set PLUGIN to the path of FacebookClangPlugin.dylib}
DEPTH=${DEPTH:-24}
CPU_LIMIT=${CPU_LIMIT:-5}
SHAPE=${SHAPE:-pair}

# the translation unit, read by the compiler from its standard input
translation_unit() {
  python3 -c "
import sys
n, shape = int(sys.argv[1]), sys.argv[2]
leaf = 'a_leaf_type_' + 'with_a_long_name_' * 5
lines = ['struct %s {' % leaf, '  static int f() { return 0; }', '};',
         'template <class A, class B>', 'struct Pair {',
         '  static int f() { return A::f() + B::f(); }', '};',
         'using L0 = Pair<%s, %s>;' % (leaf, leaf)]
for i in range(1, n + 1):
    lines.append('using L%d = Pair<L%d, L%d>;' % (i, i - 1, i - 1))
if shape == 'member':
    lines += ['template <class T>', 'struct Parent {', '  template <class U>', '  struct Member {};', '};',
              'template <class T>', 'int via() { return 0; }',
              'int use() { return via<Parent<L%d>::Member<%s>>(); }' % (n, leaf)]
else:
    lines.append('int use() { return L%d::f(); }' % n)
print('\n'.join(lines))
" "$DEPTH" "$SHAPE"
}

translation_unit | ( ulimit -t "$CPU_LIMIT"
  "$CLANG" -x c++ -std=c++14 -c - -o /dev/null \
    -Xclang -load -Xclang "$PLUGIN" \
    -Xclang -add-plugin -Xclang BiniouASTExporter \
    -Xclang -plugin-arg-BiniouASTExporter -Xclang - \
    -Xclang -plugin-arg-BiniouASTExporter -Xclang PREPEND_CURRENT_DIR=1 \
    -Xclang -plugin-arg-BiniouASTExporter -Xclang MAX_STRING_SIZE=65535 \
    > /dev/null 2>&1 )
STATUS=$?
if [ $STATUS -ne 0 ]; then
  printf '[!] exporting %s levels of nested template names (%s) used more than %ss of CPU\n' \
    "$DEPTH" "$SHAPE" "$CPU_LIMIT"
  exit 1
fi
printf '[+] exported %s levels of nested template names (%s) within %ss of CPU\n' \
  "$DEPTH" "$SHAPE" "$CPU_LIMIT"
