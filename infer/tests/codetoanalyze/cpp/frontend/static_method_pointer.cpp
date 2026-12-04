/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace static_method_pointer {

struct Callbacks {
  static int square(int x) { return x * x; }
};

using Fn = int (*)(int);

Fn implicit_decay() { return Callbacks::square; }

Fn address_of() { return &Callbacks::square; }

Fn through_object(Callbacks& c) { return c.square; }

int call_through_pointer(int x) {
  Fn f = Callbacks::square;
  return f(x);
}

struct Overloads {
  static int pick(int x) { return x; }
  static int pick(double) { return 0; }
};

int call_selected_overload(int x) { return static_cast<Fn>(&Overloads::pick)(x); }

} // namespace static_method_pointer
