/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <cstddef>

namespace trivial_destructor_byte {

// A non-owning view whose destructor is trivial although user-declared.
template <class T>
struct View {
  T* data_;
  explicit View(T* data) : data_(data) {}
  ~View() = default;
};

// Copying an indeterminate std::byte is allowed and only a later use of it is not, but Pulse
// reports any read of one. A view that may reach such storage keeps its destructor undefined, so
// these behave as before.

int indeterminate_byte_copy_ok() {
  std::byte source;
  { View<std::byte> v(&source); }
  std::byte dest = source;
  dest = std::byte{42};
  return std::to_integer<int>(dest);
}

// the call to the undefined destructor havocs [source]
int FN_indeterminate_byte_used_bad() {
  std::byte source;
  { View<std::byte> v(&source); }
  std::byte dest = source;
  return std::to_integer<int>(dest);
}

// The destructor of a view of int storage does nothing, so the read is still uninitialized.
int indeterminate_int_after_view_bad() {
  int source;
  { View<int> v(&source); }
  return source;
}

} // namespace trivial_destructor_byte
