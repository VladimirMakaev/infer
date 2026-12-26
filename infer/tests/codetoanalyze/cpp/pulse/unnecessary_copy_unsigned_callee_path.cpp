/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <vector>

namespace unnecessary_copy_unsigned_callee_path {

unsigned input();
int flag();

struct Box {
  std::vector<int> items;
};

// with cap == 0, n + 1 <= cap has no unsigned solution: only the second
// return is feasible
static int fits(unsigned cap) {
  unsigned n = input();
  if (n + 1 <= cap) {
    return 1;
  }
  return 0;
}

// the only modification of the copy is on a path that fits(0) rules out, so
// the copy is never modified
int copy_modified_on_infeasible_path_bad(const Box& b) {
  Box c = b;
  if (fits(0)) {
    c.items.push_back(1);
  }
  return c.items.size();
}

int copy_modified_on_feasible_path_ok(const Box& b) {
  Box c = b;
  if (flag()) {
    c.items.push_back(1);
  }
  return c.items.size();
}

int copy_never_modified_bad(const Box& b) {
  Box c = b;
  return c.items.size();
}

} // namespace unnecessary_copy_unsigned_callee_path
