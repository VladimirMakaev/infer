/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace tenv_function_type_cycle {
void sink(int);
template <typename Signature> struct Wrap;
template <typename R> struct Wrap<R()> { int tag; };
template <typename R, typename A> struct Wrap<R(A)> { Wrap<R()> inner; int tag; };
template <typename R, typename A, typename B> struct Wrap<R(A, B)> { Wrap<R(A)> inner; int tag; };
using Big = Wrap<void(int, int)>;

// Avoid aggregate zero-initialization: this tests the backend type walks.
int uninit_local_bad() {
  Big value;
  return value.tag;
}

int initialized_local_ok() {
  Big value;
  value.tag = 1;
  return value.tag;
}

void copy_path(const Big& source) {
  Big copy = source;
  sink(copy.tag);
}

void by_value_path(Big value) {
  sink(value.tag);
}
} // namespace tenv_function_type_cycle
