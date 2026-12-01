/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace tenv_non_function_control {
void sink(int);
template <typename T> struct Nest;
template <> struct Nest<char> { int tag; };
template <> struct Nest<short> { Nest<char> inner; int tag; };
template <> struct Nest<int> { Nest<short> inner; int tag; };
using Big = Nest<int>;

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
} // namespace tenv_non_function_control
