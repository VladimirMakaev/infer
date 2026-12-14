/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

extern "C" void* malloc(unsigned long size);
extern "C" void free(void* ptr);

namespace null_origins {

struct Cell {
  bool flag_;

  Cell* mark(bool flag) {
    flag_ = flag;
    return this;
  }
};

// Either allocation may fail: one report, with its own trace, for each.
void either_allocation_bad(bool small) {
  free(static_cast<Cell*>(small ? malloc(sizeof(Cell)) : malloc(2 * sizeof(Cell)))->mark(small));
}

// A failed allocation or the literal null: one report for each.
void allocation_or_null_bad(bool flag) {
  free(static_cast<Cell*>(flag ? malloc(sizeof(Cell)) : nullptr)->mark(flag));
}

void checked_either_allocation_ok(bool small) {
  void* raw = small ? malloc(sizeof(Cell)) : malloc(2 * sizeof(Cell));
  if (Cell* cell = static_cast<Cell*>(raw)) {
    free(cell->mark(small));
  }
}

} // namespace null_origins
