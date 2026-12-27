/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A skipped const call's result is related to its receiver's address, so a store into the receiver
// or a reconstruction at the same address keeps the old result (the FN_ functions below).
#include <chrono>
#include <functional>
#include <new>

namespace addr_relation_writes {

using Duration = std::chrono::duration<long long>;

struct Box {
  long long raw;
  long long get() const; // returns raw, defined in another file: a skipped call here
};

void observe(const Duration& value); // declared only; cannot change a const object

// Two objects built from the same input: the second count is not tied to the first, so the
// dereference after the reconstruction is reachable.
int reconstruct_bad(long long initial) {
  Duration first(initial);
  Duration second(initial);
  if (first.count() != 0) {
    return 0;
  }
  (void)second.count();
  new (&second) Duration(1);
  int* pointer = nullptr;
  return second.count() == 1 ? *pointer : 0;
}

// FN: the reconstruction at the same address keeps count's earlier result
int FN_same_object_reconstruct_bad(long long initial) {
  Duration value(initial);
  if (value.count() != 0) {
    return 0;
  }
  new (&value) Duration(1);
  int* pointer = nullptr;
  return value.count() == 1 ? *pointer : 0;
}

// FN: the store into the receiver keeps get's earlier result
int FN_same_object_rewrite_bad(long long seed) {
  Box box{seed};
  if (box.get() != 0) {
    return 0;
  }
  box.raw = 1;
  int* pointer = nullptr;
  return box.get() == 1 ? *pointer : 0;
}

// Guards that must stay: nothing, std::ref or a read-only observer between the two counts
int nothing_between_ok(long long initial) {
  Duration value(initial);
  if (value.count() != 0) {
    return 0;
  }
  int* pointer = nullptr;
  return value.count() == 1 ? *pointer : 0;
}

int std_ref_between_ok(long long initial) {
  Duration value(initial);
  if (value.count() != 0) {
    return 0;
  }
  auto ref = std::ref(value);
  (void)ref;
  int* pointer = nullptr;
  return value.count() == 1 ? *pointer : 0;
}

int observer_between_ok(long long initial) {
  const Duration value(initial);
  if (value.count() != 0) {
    return 0;
  }
  observe(value);
  int* pointer = nullptr;
  return value.count() == 1 ? *pointer : 0;
}

} // namespace addr_relation_writes
