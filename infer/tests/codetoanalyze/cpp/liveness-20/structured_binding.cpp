/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace structured_binding {
struct S {
  int x;
  int y;
};

void do_structured_binding_ref_ok(S& a) {
  auto& [x, y] = a;
  x = 42;
  y = 52;
}

S make(int);

// a lambda in a function-local static's initialiser that captures a binding
// reads no variable of this frame that could be reported: bindings, and the
// object they name, are never reported as dead stores
int static_init_captures_binding_by_value_ok(int i) {
  auto [x, y] = make(i);
  static int s = [x]() { return x; }();
  return s;
}

int static_init_captures_binding_by_reference_ok(int i) {
  auto [x, y] = make(i);
  static int s = [&x]() { return x; }();
  return s;
}
} // namespace structured_binding
