/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Known false positives. A default member initializer of a union member writes only that member.
// When the initializer is a constant 0 the whole storage of the member is zero, so every other
// member no larger than it reads as zero too, but the other members stay unknown: a check of one
// member does not decide the other, and a dereference guarded by it is reported. The FP_ rows
// disappear when a constant-0 initializer zeroes the overlapping members; the _bad control reads
// through the zeroed pointer member itself and must stay reported.

namespace union_default_member_initializer {

union Storage {
  int* ptr = nullptr;
  unsigned long bits;
};

struct Slot {
  Storage storage;
  bool empty() const { return storage.bits == 0; }
  int get() const { return *storage.ptr; }
};

int FP_guarded_by_other_member_ok() {
  Slot slot;
  if (slot.empty()) {
    return 0;
  }
  return slot.get();
}

int FP_local_union_guarded_by_other_member_ok() {
  Storage s;
  if (s.bits == 0) {
    return 0;
  }
  return *s.ptr;
}

int read_initialized_null_member_bad() {
  Slot slot;
  return slot.get();
}

} // namespace union_default_member_initializer
