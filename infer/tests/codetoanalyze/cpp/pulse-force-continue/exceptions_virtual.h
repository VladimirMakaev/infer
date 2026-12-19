/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace force_continue_virtual {

struct AlwaysThrows {
  int value;
  explicit AlwaysThrows(int n) : value(n) {}
  AlwaysThrows(const AlwaysThrows&) { throw 1; }
};

struct Receiver {
  virtual void run(const AlwaysThrows& a);
};

int deref_after_virtual_call_bad(Receiver& receiver, const AlwaysThrows& a);

} // namespace force_continue_virtual
