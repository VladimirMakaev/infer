/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <array>
#include <cstddef>

// A const integral local initialised with a constant can be used in a constant
// expression. The compiler folds such a use, so it leaves no read of the
// variable at run time. The static_assert form is pinned in
// sizeof_only_read.cpp (FP_static_assert_operand_ok) and the class template
// argument form in non_type_template_param.cpp (instanciateTemplateConstOk_FP).

namespace const_local_constant_expression {

template <int N>
int helper() {
  return N;
}

// KNOWN LIMITATION: a const local whose only uses the compiler folds (template
// argument, array bound) has no runtime read, so its store looks dead.
int FP_template_argument_ok() {
  const int n = 4;
  return helper<n>();
}

// KNOWN LIMITATION: as above, with the local used as an array bound.
int FP_array_bound_ok() {
  const std::size_t k = 16;
  std::array<int, k> a{};
  return (int)a.size();
}

// The same local read at run time.
int runtime_use_ok() {
  const int n = 4;
  return n + 1;
}

// TRUE POSITIVE: overwritten before any read.
int dead_store_bad(int a) {
  int x = a + 1;
  x = a - 1;
  return x;
}

} // namespace const_local_constant_expression
