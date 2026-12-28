/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Pulse reads the value of a global constant from its initializer, which the scheduler starts
// before the procedures that read the global. The reports below must not depend on whether a
// reader or the initializer's own job analyzes the initializer.

namespace global_initializer_order {

int* make_null_cell() { return nullptr; }

int* make_valid_cell() {
  static int cell;
  return &cell;
}

int* const kNullCell = make_null_cell();
int* const kValidCell = make_valid_cell();

void write_through_null_cell_bad() { *kNullCell = 1; }

int read_through_null_cell_bad() { return *kNullCell; }

// control: the same null value without a global or an initializer
int read_through_helper_bad() { return *make_null_cell(); }

void write_through_null_cell_after_call_bad() {
  int* other = make_valid_cell();
  *other = 2;
  *kNullCell = *other;
}

void write_through_valid_cell_ok() { *kValidCell = 1; }

int read_through_valid_cell_ok() { return *kValidCell; }

void check_null_cell_ok() {
  if (kNullCell != nullptr) {
    *kNullCell = 1;
  }
}

} // namespace global_initializer_order
