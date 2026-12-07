/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "untranslated/scoped_enum_constants.h"

namespace untranslated {

enum class choice { compile_time = 7, runtime = 9 };

constexpr choice choose() {
  if consteval {
    return choice::compile_time;
  } else {
    return choice::runtime;
  }
}

} // namespace untranslated

#include "untranslated/chosen_constant.h"

namespace untranslated_constants {

int named_enumeration_constant_ok() {
  int* p = nullptr;
  if (untranslated::order_seq_cst != untranslated::order::seq_cst) {
    return *p;
  }
  return 0;
}

int named_enumeration_constant_bad() {
  int* p = nullptr;
  if (untranslated::order_seq_cst == untranslated::order::seq_cst) {
    return *p;
  }
  return 0;
}

int enumerator_value_ok() {
  int* p = nullptr;
  if (static_cast<unsigned>(untranslated::kind_second) != 9) {
    return *p;
  }
  return 0;
}

int same_name_as_standard_constant_ok() {
  int* p = nullptr;
  if (static_cast<unsigned>(untranslated::memory_order_relaxed) != 7) {
    return *p;
  }
  return 0;
}

int static_member_constant_ok() {
  int* p = nullptr;
  if (untranslated::holder::member != untranslated::kind::first ||
      untranslated::template_holder<int>::member !=
          untranslated::kind::second) {
    return *p;
  }
  return 0;
}

int unscoped_enumeration_constant_ok() {
  int* p = nullptr;
  if (untranslated::unscoped_b_constant != untranslated::unscoped_b) {
    return *p;
  }
  return 0;
}

// besides integer constants, the initializer is only translated for [constexpr]
// constants of an enumeration type
int FP_const_not_constexpr_ok() {
  int* p = nullptr;
  if (untranslated::const_kind != untranslated::kind::second) {
    return *p;
  }
  return 0;
}

int FP_constexpr_pointer_constant_ok() {
  int* p = nullptr;
  if (untranslated::no_pointer != nullptr) {
    return *p;
  }
  return 0;
}

int computed_constant_bad() {
  int* p = nullptr;
  if (untranslated::computed_kind == untranslated::kind::first) {
    return *p;
  }
  return 0;
}

// clang computes these values, which the translation of the initializers would
// not: they stay unknown
static_assert(untranslated::narrowed == untranslated::small::one);
static_assert(untranslated::float_bits == untranslated::large::float_one);
static_assert(untranslated::chosen == untranslated::choice::compile_time);

int narrowed_constant_bad() {
  int* p = nullptr;
  if (untranslated::narrowed == untranslated::small::one) {
    return *p;
  }
  return 0;
}

int float_bits_constant_bad() {
  int* p = nullptr;
  if (untranslated::float_bits == untranslated::large::float_one) {
    return *p;
  }
  return 0;
}

int consteval_chosen_constant_bad() {
  int* p = nullptr;
  if (untranslated::chosen == untranslated::choice::compile_time) {
    return *p;
  }
  return 0;
}

} // namespace untranslated_constants
