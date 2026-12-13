/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>

namespace input_disjuncts {

// At the limit of 2 the helper keeps the abort (mode 0) and the null dereference (a null p); its
// return is the live path the limit would drop, and it is kept beyond the limit instead.
int helper(int mode, int* p) {
  if (mode == 0) {
    abort();
  }
  if (p == nullptr) {
    *p = 1;
  }
  return mode;
}

// Two input disjuncts reach the call: X (p points to a local: the abort and the return apply, the
// null dereference does not) and Y (p is null: the null dereference applies). The return applied
// beyond the limit for X must not take the slot that lets Y run, in either order.
void input_disjunct_after_rescue_x_first_bad(int mode) {
  int a = 0;
  int* p = nullptr;
  if (mode != 7) {
    p = &a;
  }
  helper(mode, p);
}

void input_disjunct_after_rescue_y_first_bad(int mode) {
  int a = 0;
  int* p = &a;
  if (mode == 7) {
    p = nullptr;
  }
  helper(mode, p);
}

} // namespace input_disjuncts
