/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace trivial_destructor_selected {

// Clang selects one of the two constrained destructors for each specialization: the defaulted
// one is trivial and does nothing, and the other one keeps its effect.
template <bool Trivial>
struct Selected {
  int** slot;
  ~Selected()
    requires Trivial
  = default;
  ~Selected()
    requires(!Trivial)
  {
    *slot = nullptr;
  }
};

int selected_non_trivial_destructor_runs_bad() {
  int value = 1;
  int* slot = &value;
  { Selected<false> s{&slot}; }
  return *slot;
}

int selected_trivial_destructor_keeps_slot_ok() {
  int value = 1;
  int* slot = &value;
  { Selected<true> s{&slot}; }
  return *slot;
}

} // namespace trivial_destructor_selected
