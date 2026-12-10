/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// internal_linkage_tu2.cpp, captured with this file, defines globals of the same names with other
// values. Each is private to its translation unit: a const variable at namespace scope, a static
// one, and a variable of an anonymous namespace (internal_linkage_counter.h).

#include "internal_linkage_declared.h"
#include "internal_linkage_shared.h"
#define INTERNAL_LINKAGE_COUNTER 10
#include "internal_linkage_counter.h"

namespace internal_linkage {

namespace cfg {
constexpr int kSlots = 1;
}

static constexpr int kStaticSlots = 2;

int one_slot_ok() {
  if (cfg::kSlots != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int one_slot_bad() {
  if (cfg::kSlots == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int static_slots_is_two_ok() {
  if (kStaticSlots != 2) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// a use through an extern declaration that comes before the definition reads the unit's own
// object, as does a use through an extern redeclaration after it
namespace {
extern const int kLaterCount;
extern int* const kLaterPointer;
} // namespace

int count_before_definition_ok() {
  if (kLaterCount != 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int count_before_definition_bad() {
  if (kLaterCount == 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int pointer_before_definition_bad() { return *kLaterPointer; }

namespace {
const int kLaterCount = 7;
int* const kLaterPointer = nullptr;
} // namespace

// declared in the anonymous namespace of internal_linkage_declared.h, defined in this one
int declared_count_before_definition_ok() {
  if (kDeclaredCount != 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int declared_count_before_definition_bad() {
  if (kDeclaredCount == 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int declared_pointer_before_definition_bad() { return *kDeclaredPointer; }

namespace {
const int kDeclaredCount = 7;
int* const kDeclaredPointer = nullptr;
} // namespace

int declared_count_after_definition_bad() {
  if (kDeclaredCount == 7) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int declared_pointer_after_definition_bad() { return *kDeclaredPointer; }

// so does a use through a block-scope extern declaration of a static global
static int* const kBlockScopePointer = nullptr;

int block_scope_extern_pointer_bad() {
  extern int* const kBlockScopePointer;
  return *kBlockScopePointer;
}

const int kRedeclaredCount = 9;
extern const int kRedeclaredCount;

int redeclared_count_ok() {
  if (kRedeclaredCount != 9) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int redeclared_count_bad() {
  if (kRedeclaredCount == 9) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

#if __cplusplus >= 201703L
int counter_is_ten_ok() {
  if (kCounter != 10) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int counter_is_ten_bad() {
  if (kCounter == 10) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int shared_is_seven_in_tu1_ok() {
  if (kShared != 7 || twice_v<3> != 6) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}
#endif

} // namespace internal_linkage
