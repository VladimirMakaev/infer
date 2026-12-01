/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#if __cplusplus >= 201703L
namespace tenv_noexcept_cycle {
void sink(int);
template <typename Signature> struct Wrap;
template <typename R, typename... Args> struct Wrap<R(Args...)> { int tag; };
template <typename R, typename... Args> struct Wrap<R(Args...) noexcept> {
  Wrap<R(Args...)> inner;
  int tag;
};
using Big = Wrap<void(int) noexcept>;

// These are distinct C++ types even when their translated signatures share a name.
// No aggregate zero-initialization: the Pulse walks, rather than frontend zero-fill, are tested.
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
} // namespace tenv_noexcept_cycle
#endif
