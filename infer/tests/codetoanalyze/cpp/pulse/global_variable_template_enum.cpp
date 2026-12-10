/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Reading a global constant runs its initializer, which is found again from the global. Two
// instantiations of one variable template can have template arguments that translate alike (an
// enum argument becomes int), and a constant with internal linkage is private to its translation
// unit: neither may share an initializer with another object.

namespace {
constexpr int kInternalThree = 3;
}

// the initializer of a constant with internal linkage is found in its own translation unit
int internal_constant_is_three_ok() {
  if (kInternalThree != 3) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int internal_constant_is_three_bad() {
  if (kInternalThree == 3) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

#if __cplusplus >= 201703L

enum class Small { A, B, C };
enum class Large { A, B, C, D, E, F, G, H };

template <typename E>
struct EnumTraits;

template <>
struct EnumTraits<Small> {
  static constexpr int size = 3;
};

template <>
struct EnumTraits<Large> {
  static constexpr int size = 8;
};

template <typename E>
inline constexpr int count_v = EnumTraits<E>::size;

int small_count_is_three_ok() {
  if (count_v<Small> != 3) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int large_count_is_eight_ok() {
  if (count_v<Large> != 8) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int small_count_is_three_bad() {
  if (count_v<Small> == 3) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int large_count_is_eight_bad() {
  if (count_v<Large> == 8) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// two reads of one instantiation read one object
int same_instantiation_twice_ok() {
  if (count_v<Large> + count_v<Large> != 16) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// a variable template with internal linkage: instantiations differ AND the object is private to
// the translation unit
namespace {
template <typename E>
constexpr int internal_count_v = EnumTraits<E>::size;
}

int anonymous_namespace_template_two_instantiations_ok() {
  if (internal_count_v<Small> != 3 || internal_count_v<Large> != 8) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

#endif // __cplusplus >= 201703L
