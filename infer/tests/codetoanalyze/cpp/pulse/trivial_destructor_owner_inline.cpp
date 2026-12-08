/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Two distinct classes whose names differ only by an inline namespace.
namespace trivial_destructor_owner_inline {
inline namespace v1 {
struct Holder {
  int* target;
  ~Holder() = default;
};
} // namespace v1
inline namespace v2 {
struct Holder {
  int* target;
  ~Holder(); // may write *target
};
} // namespace v2

void inline_namespace_trivial_destructor_keeps_pointee_ok() {
  int x = 0;
  { v1::Holder holder{&x}; }
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void inline_namespace_unknown_destructor_may_write_pointee_bad() {
  int x = 0;
  { v2::Holder holder{&x}; }
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

} // namespace trivial_destructor_owner_inline
