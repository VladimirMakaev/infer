/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <initializer_list>
#include <map>
#include <string>

namespace container_checked_keys_range_helper {

// The key is a string, so `find` takes the generic associative-container
// model: it ignores the key and names a fresh element on every call.
struct Table {
  std::map<std::string, int*> slots;

  int* slot(const std::string& name) const {
    const auto it = slots.find(name);
    return it == slots.end() ? nullptr : it->second;
  }
};

// The helper has internal linkage and its only caller, sum_if_present_ok,
// has already checked that `name` is in both tables, so neither lookup in the
// loop can miss. Pulse judges the helper on its own: the miss branch
// (`it == end()`) leaves no condition on the caller's state, so the null
// return is reported here as manifest. In addition, the loop variable read
// from the braced list is not tied to `first` or `second`, so the helper's
// summary does not even mention the caller's maps.
static int FP_sum_checked_slots_ok(const Table& first,
                                   const Table& second,
                                   const std::string& name) {
  int sum = 0;
  for (const Table* table : {&first, &second}) {
    sum += *table->slot(name);
  }
  return sum;
}

int sum_if_present_ok(const Table& first,
                      const Table& second,
                      const std::string& name) {
  if (first.slot(name) == nullptr || second.slot(name) == nullptr) {
    return 0;
  }
  return FP_sum_checked_slots_ok(first, second, name);
}

// The same without the loop: still reported, from the miss branch alone.
static int FP_add_checked_slots_ok(const Table& first,
                                   const Table& second,
                                   const std::string& name) {
  return *first.slot(name) + *second.slot(name);
}

int add_if_present_ok(const Table& first,
                      const Table& second,
                      const std::string& name) {
  if (first.slot(name) == nullptr || second.slot(name) == nullptr) {
    return 0;
  }
  return FP_add_checked_slots_ok(first, second, name);
}

// TRUE POSITIVES: the same lookup with no check, and a definite null.
int unchecked_slot_bad(const Table& table, const std::string& name) {
  return *table.slot(name);
}

int definite_null_bad() {
  int* slot = nullptr;
  return *slot;
}

} // namespace container_checked_keys_range_helper
