/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The callees of noexcept_function_type_args.cpp, captured in another translation unit: the
// caller must name these methods the same way to find their summaries.

namespace noexcept_function_type_args {

template <class Sig>
struct Callback {
  int* get() const;
};

template <>
int* Callback<int() noexcept>::get() const {
  return nullptr;
}

template <>
int* Callback<int()>::get() const {
  static int x;
  return &x;
}

} // namespace noexcept_function_type_args
