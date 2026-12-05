/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A default member initializer of a union member that stores a constant 0 into a member no other
// member is larger than zeroes the whole storage, so every other member reads zero too: a check of
// one member decides the other. The _bad control reads through the zeroed pointer member itself.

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

int guarded_by_other_member_ok() {
  Slot slot;
  if (slot.empty()) {
    return 0;
  }
  return slot.get();
}

int local_union_guarded_by_other_member_ok() {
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
