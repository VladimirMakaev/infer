/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

extern "C" void* malloc(unsigned long size);
extern "C" void free(void* ptr);

namespace null_report_identity {

struct Cell {
  bool flag_;

  Cell* mark(bool flag) {
    flag_ = flag;
    return this;
  }
};

// A failed allocation and the literal null reach one dereference. Each is a report of its own,
// with its own hash, although neither message names the integer variable that holds 0.
void allocation_or_null_bad(bool first, bool second) {
  if (first && second) {
    return;
  }
  free((first ? static_cast<Cell*>(malloc(sizeof(Cell))) : nullptr)
           ->mark(first ? second : first));
}

#define PICK(choice) ((choice) ? static_cast<Cell*>(malloc(sizeof(Cell))) : nullptr)

// the same two nulls from one macro expansion, which gives both of them one location
void macro_allocation_or_null_bad(bool first, bool second) {
  if (first && second) {
    return;
  }
  free(PICK(first)->mark(first ? second : first));
}

// one dereference in a template, a different null in each instantiation
template <bool UseAllocation>
void instantiation_origins_bad(bool first, bool second) {
  if (UseAllocation ? first : second) {
    return;
  }
  free(PICK(UseAllocation)->mark(UseAllocation ? first : second));
}

template void instantiation_origins_bad<true>(bool, bool);
template void instantiation_origins_bad<false>(bool, bool);

// The same null in two instances: the integer one leaves `value` out of its message, the pointer
// one names it. They were one report and stay one once duplicates are filtered.
template <class T>
void same_null_in_instances_bad(T value) {
  if (!value) {
    free(static_cast<Cell*>(malloc(sizeof(Cell)))->mark(static_cast<bool>(value)));
  }
}

template void same_null_in_instances_bad<int>(int);
template void same_null_in_instances_bad<void*>(void*);

} // namespace null_report_identity
