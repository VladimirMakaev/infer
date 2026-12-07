/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace computed_count_memory_safety {

// A loop count computed by the caller: these memory errors stay reported where they are, both
// without callers and with concrete callers.

void zero_loop(int* p, long n) {
  for (; n > 0; --n) {
    *p = 0;
  }
}

void null_loop_diff_bad(long n, long size) { zero_loop(nullptr, n - size); }

void freed_loop_diff_bad(long n, long size) {
  int* p = new int;
  delete p;
  zero_loop(p, n - size);
}

void guarded_null_loop_diff_bad(long n, long size) {
  if (n > size) {
    zero_loop(nullptr, n - size);
  }
}

void guarded_freed_loop_diff_bad(long n, long size) {
  if (n > size) {
    int* p = new int;
    delete p;
    zero_loop(p, n - size);
  }
}

// reported in the callees above
void concrete_null_caller() { null_loop_diff_bad(2, 1); }

void concrete_free_caller() { freed_loop_diff_bad(2, 1); }

} // namespace computed_count_memory_safety
