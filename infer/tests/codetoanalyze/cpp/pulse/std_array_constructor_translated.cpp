/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <string>

// Unlike the one of <array>, this definition of std::array is translated, and
// its default constructor is written out: the body of that constructor must be
// applied, as for any other translated callee. Procedures are shared by name
// across files, so no other test uses these instantiations.
_LIBCPP_BEGIN_NAMESPACE_STD
template <class _Tp, size_t _Size>
struct array {
  _Tp __elems_[_Size];
  array() { __elems_[0] = _Tp(); }
};
_LIBCPP_END_NAMESPACE_STD

namespace std_array_constructor_translated {

int translated_default_constructor_null_deref_bad() {
  std::array<long*, 7> a;
  return *a.__elems_[0];
}

int translated_default_constructor_string_guard_ok() {
  std::string s("guard");
  std::array<long, 7> a;
  if (s == s) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

struct Node {
  int* next;
  Node() : next(nullptr) {}
};

int translated_nontrivial_string_guard_ok() {
  std::string s("guard");
  std::array<Node, 2> a;
  if (s == s) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

int translated_default_constructed_element_null_deref_bad() {
  std::array<Node, 2> a;
  return *a.__elems_[1].next;
}

} // namespace std_array_constructor_translated
