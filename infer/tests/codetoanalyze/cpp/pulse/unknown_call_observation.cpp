/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace unknown_call_observation {

extern int declared_only(int);

int no_summary_ok(int value) { return declared_only(value); }

int unresolved_ok(int (*call)(int), int value) { return call(value); }

struct Item {
  int value;
};

void update_pair(Item* left, Item* right) {
  left->value = 1;
  right->value += 2;
}

int alias_application_ok() {
  Item item{0};
  update_pair(&item, &item);
  return item.value;
}

[[noreturn]] void terminal();

int terminal_control_ok() {
  terminal();
  return 0;
}

} // namespace unknown_call_observation
