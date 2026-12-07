/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <array>
#include <string>

#include "std_array_opaque_specialization.h"

// Specializations of std::array that run default member initializers are not
// POD, so their default constructors are not taken to do nothing, whether
// their bodies are translated (defined here) or not (in the header above).

namespace std_array_constructor_specialization {

struct TranslatedItem {
  int i;
};
TranslatedItem translated_live{7};
TranslatedItem* change_translated_guard();

} // namespace std_array_constructor_specialization

_LIBCPP_BEGIN_NAMESPACE_STD
template <>
struct array<std_array_constructor_specialization::TranslatedItem*, 2> {
  std_array_constructor_specialization::TranslatedItem* __elems_[2] = {
      &std_array_constructor_specialization::translated_live,
      &std_array_constructor_specialization::translated_live};
};

template <>
struct array<std_array_constructor_specialization::TranslatedItem*, 3> {
  std_array_constructor_specialization::TranslatedItem* __elems_[3] = {
      std_array_constructor_specialization::change_translated_guard(),
      &std_array_constructor_specialization::translated_live,
      &std_array_constructor_specialization::translated_live};
};
_LIBCPP_END_NAMESPACE_STD

namespace std_array_constructor_specialization {

OpaqueItem opaque_live{7};

int opaque_initialized_read_ok() {
  return std::array<OpaqueItem*, 2>().__elems_[0]->i;
}

int opaque_initialized_guard_bad() {
  auto a = std::array<OpaqueItem*, 2>();
  if (a.__elems_[0] != nullptr) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int opaque_initialized_temporary_guard_bad() {
  if (std::array<OpaqueItem*, 2>().__elems_[0] != nullptr) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

static std::string* guard_to_change = nullptr;

OpaqueItem* change_opaque_guard() {
  if (guard_to_change) {
    *guard_to_change = "y";
  }
  return &opaque_live;
}

int opaque_initializer_changes_string_bad() {
  std::string current("x");
  std::string expected("x");
  guard_to_change = &current;
  std::array<OpaqueItem*, 3> a;
  guard_to_change = nullptr;
  if (current == expected) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

int translated_initialized_read_ok() {
  return std::array<TranslatedItem*, 2>().__elems_[0]->i;
}

int translated_initialized_guard_bad() {
  auto a = std::array<TranslatedItem*, 2>();
  if (a.__elems_[0] != nullptr) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

TranslatedItem* change_translated_guard() {
  if (guard_to_change) {
    *guard_to_change = "y";
  }
  return &translated_live;
}

int translated_initializer_changes_string_bad() {
  std::string current("x");
  std::string expected("x");
  guard_to_change = &current;
  std::array<TranslatedItem*, 3> a;
  guard_to_change = nullptr;
  if (current == expected) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

} // namespace std_array_constructor_specialization
