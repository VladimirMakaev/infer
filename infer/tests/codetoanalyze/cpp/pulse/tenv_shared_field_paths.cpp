/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace tenv_shared_field_paths {
struct Leaf { int value; int guard; };
struct Pair { Leaf left; Leaf right; };

int first_path_bad() {
  Pair value;
  return value.left.value;
}

int second_path_bad() {
  Pair value;
  return value.right.guard;
}

int first_write_keeps_second_uninitialized_bad() {
  Pair value;
  value.left.value = 1;
  return value.right.value;
}

int both_paths_initialized_ok() {
  Pair value;
  value.left.value = 1;
  value.left.guard = 2;
  value.right.value = 3;
  value.right.guard = 4;
  return value.left.value + value.right.guard;
}

template <unsigned Depth> struct Deep {
  Deep<Depth - 1> inner;
  int value;
};
template <> struct Deep<0> { int value; int guard; };

// Every template level has a distinct name; a cycle guard must not truncate this chain.
int deep_type_bad() {
  Deep<64> value;
  return value
      .inner.inner.inner.inner.inner.inner.inner.inner
      .inner.inner.inner.inner.inner.inner.inner.inner
      .inner.inner.inner.inner.inner.inner.inner.inner
      .inner.inner.inner.inner.inner.inner.inner.inner
      .inner.inner.inner.inner.inner.inner.inner.inner
      .inner.inner.inner.inner.inner.inner.inner.inner
      .inner.inner.inner.inner.inner.inner.inner.inner
      .inner.inner.inner.inner.inner.inner.inner.inner
      .value;
}

int deep_type_initialized_ok() {
  Deep<64> value{};
  return value
      .inner.inner.inner.inner.inner.inner.inner.inner
      .inner.inner.inner.inner.inner.inner.inner.inner
      .inner.inner.inner.inner.inner.inner.inner.inner
      .inner.inner.inner.inner.inner.inner.inner.inner
      .inner.inner.inner.inner.inner.inner.inner.inner
      .inner.inner.inner.inner.inner.inner.inner.inner
      .inner.inner.inner.inner.inner.inner.inner.inner
      .inner.inner.inner.inner.inner.inner.inner.inner
      .value;
}
} // namespace tenv_shared_field_paths
