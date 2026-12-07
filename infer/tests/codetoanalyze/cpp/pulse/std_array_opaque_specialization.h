/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The line directive moves these declarations out of the project, like the
// headers of the standard library, so that their bodies are not translated.
#line 9 "/opaque/std_array_opaque_specialization.h"
#include <array>

namespace std_array_constructor_specialization {
struct OpaqueItem {
  int i;
};
extern OpaqueItem opaque_live;
OpaqueItem* change_opaque_guard();
} // namespace std_array_constructor_specialization

_LIBCPP_BEGIN_NAMESPACE_STD
// Aggregates of one array member, like std::array, whose implicit default
// constructors run default member initializers.
template <>
struct array<std_array_constructor_specialization::OpaqueItem*, 2> {
  std_array_constructor_specialization::OpaqueItem* __elems_[2] = {
      &std_array_constructor_specialization::opaque_live,
      &std_array_constructor_specialization::opaque_live};
};

template <>
struct array<std_array_constructor_specialization::OpaqueItem*, 3> {
  std_array_constructor_specialization::OpaqueItem* __elems_[3] = {
      std_array_constructor_specialization::change_opaque_guard(),
      &std_array_constructor_specialization::opaque_live,
      &std_array_constructor_specialization::opaque_live};
};
_LIBCPP_END_NAMESPACE_STD
