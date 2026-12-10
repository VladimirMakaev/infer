/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// the same names as in internal_linkage_tu1.cpp, other objects with other values

#define INTERNAL_LINKAGE_DEFINE_DECLARED
#include "internal_linkage_declared.h"
#include "internal_linkage_shared.h"
#define INTERNAL_LINKAGE_COUNTER 20
#include "internal_linkage_counter.h"

namespace internal_linkage {

namespace cfg {
constexpr int kSlots = 15;
}

static constexpr int kStaticSlots = 30;

int fifteen_slots_ok() {
  if (cfg::kSlots != 15) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int fifteen_slots_bad() {
  if (cfg::kSlots == 15) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int static_slots_is_thirty_ok() {
  if (kStaticSlots != 30) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// defined in internal_linkage_declared.h for this unit
int declared_count_is_eight_ok() {
  if (kDeclaredCount != 8) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int declared_count_is_eight_bad() {
  if (kDeclaredCount == 8) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int declared_pointer_ok() { return *kDeclaredPointer; }

#if __cplusplus >= 201703L
int counter_is_twenty_ok() {
  if (kCounter != 20) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int counter_is_twenty_bad() {
  if (kCounter == 20) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int shared_is_seven_in_tu2_ok() {
  if (kShared != 7 || twice_v<3> != 6) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// one object for both units, initialized once
int shared_is_seven_bad() {
  if (kShared == 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int twice_three_is_six_bad() {
  if (twice_v<3> == 6) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}
#endif

} // namespace internal_linkage
