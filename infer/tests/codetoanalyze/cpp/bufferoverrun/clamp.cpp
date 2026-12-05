/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <stdlib.h>
#include <string.h>

struct ClampLimits {
  static constexpr int kMaxLength = 2147483647;
};

// After the clamp, [length] is min(length, kMaxLength - 1): the caller's
// length, not any value up to the bound.
char* clamped_copy(const char* value, size_t length) {
  if (length >= static_cast<size_t>(ClampLimits::kMaxLength)) {
    length = ClampLimits::kMaxLength - 1;
  }
  char* copy = static_cast<char*>(malloc(length + 1));
  if (copy == nullptr) {
    return nullptr;
  }
  memcpy(copy, value, length);
  copy[length] = 0;
  return copy;
}

char* call_clamped_copy_Good() { return clamped_copy("abcdefg", 7); }

char* call_clamped_copy_Bad() {
  char* copy = clamped_copy("abcdefg", 7);
  if (copy != nullptr) {
    copy[8] = 0;
  }
  return copy;
}

size_t clamp_to_bound(size_t n) {
  if (n > 16) {
    n = 16;
  }
  return n;
}

void call_clamp_to_bound_Good() {
  char buf[8];
  buf[clamp_to_bound(7)] = 0;
}

void call_clamp_to_bound_Bad() {
  char buf[8];
  buf[clamp_to_bound(8)] = 0;
}

// The assignment is not guarded by the variable: the value may be either.
size_t assign_on_flag(size_t n, bool flag) {
  if (flag) {
    n = 16;
  }
  return n;
}

void call_assign_on_flag_Bad(bool flag) {
  char buf[8];
  buf[assign_on_flag(7, flag)] = 0;
}
