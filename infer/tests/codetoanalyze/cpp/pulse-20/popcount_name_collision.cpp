/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// a class named like the standard library namespace: its member is not
// std::popcount
struct std {
  static int popcount(unsigned x) { return -1; }
};

int member_named_like_std_popcount_bad(unsigned x) {
  if (std::popcount(x) < 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}
