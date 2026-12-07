/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <cstdarg>
#include <new>

// the trivial default constructor of the record clang declares for `va_list`
// is not called
int first_int(int n, ...) {
  va_list args;
  va_start(args, n);
  int x = va_arg(args, int);
  va_end(args);
  return x;
}

struct Args {
  va_list list;
  int count;
  Args() : count(0) {}
};

void construct_in_buffer(void* buffer) { new (buffer) va_list; }

// a record of the same name declared in the program keeps its constructor call
namespace lookalike {
struct __va_list_tag {
  int x;
  __va_list_tag() : x(0) {}
};

int construct() {
  __va_list_tag t;
  return t.x;
}
} // namespace lookalike
