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

int identity(int value) { return value; }

int resolved_function_pointer_ok(int value) {
  int (*call)(int) = identity;
  return call(value);
}

// With --pulse-intraprocedural-only this reaches SkippedUnknownCall, not a
// placeholder model. Without that flag identity has an ordinary summary.
int generic_unknown_control_ok(int value) { return identity(value); }

struct CallbackTarget {
  int method(int value) { return value; }
};

int unresolved_member_pointer_ok(CallbackTarget* target, int (CallbackTarget::*call)(int),
                                 int value) {
  return (target->*call)(value);
}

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
