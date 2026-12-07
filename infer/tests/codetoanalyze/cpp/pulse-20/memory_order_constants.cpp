/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <atomic>

// Since C++20 the [std::memory_order_*] constants are [constexpr] globals of
// the scoped enumeration [std::memory_order], declared in the standard
// library's headers, which are not translated.
namespace memory_order_constants {

int relaxed_differs_then_null_deref_ok() {
  int* p = nullptr;
  if (std::memory_order_relaxed != std::memory_order::relaxed) {
    return *p;
  }
  return 0;
}

int relaxed_equals_then_null_deref_bad() {
  int* p = nullptr;
  if (std::memory_order_relaxed == std::memory_order::relaxed) {
    return *p;
  }
  return 0;
}

int all_six_constants_ok() {
  int* p = nullptr;
  if (std::memory_order_relaxed != std::memory_order::relaxed ||
      std::memory_order_consume != std::memory_order::consume ||
      std::memory_order_acquire != std::memory_order::acquire ||
      std::memory_order_release != std::memory_order::release ||
      std::memory_order_acq_rel != std::memory_order::acq_rel ||
      std::memory_order_seq_cst != std::memory_order::seq_cst) {
    return *p;
  }
  return 0;
}

int relaxed_is_not_seq_cst_ok() {
  int* p = nullptr;
  if (std::memory_order_relaxed == std::memory_order_seq_cst) {
    return *p;
  }
  return 0;
}

int read_twice_ok() {
  int* p = nullptr;
  std::memory_order first = std::memory_order_acquire;
  std::memory_order second = std::memory_order_acquire;
  if (first != second) {
    return *p;
  }
  return 0;
}

int* only_for_acquire(std::memory_order order, int* q) {
  if (order == std::memory_order::acquire) {
    return q;
  }
  return nullptr;
}

int acquire_passed_to_callee_ok() {
  int x = 0;
  return *only_for_acquire(std::memory_order_acquire, &x);
}

int relaxed_passed_to_callee_bad() {
  int x = 0;
  return *only_for_acquire(std::memory_order_relaxed, &x);
}

int checked_pointer_kept_across_constant_ok(std::atomic<int>& a, int* q) {
  if (q == nullptr) {
    return 0;
  }
  a.store(1, std::memory_order_release);
  return *q;
}

int null_pointer_kept_across_constant_bad(std::atomic<int>& a) {
  int* p = nullptr;
  a.store(1, std::memory_order_release);
  return *p;
}

} // namespace memory_order_constants
