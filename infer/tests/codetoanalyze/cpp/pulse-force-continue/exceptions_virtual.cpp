/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "exceptions_virtual.h"

namespace force_continue_virtual {

void Receiver::run(const AlwaysThrows& a) { AlwaysThrows copy(a); }

// the override in exceptions_virtual_override.cpp returns, and can be the target of the call
int deref_after_virtual_call_bad(Receiver& receiver, const AlwaysThrows& a) {
  receiver.run(a);
  int* p = nullptr;
  return *p;
}

// Limitation: every path of the qualified target raises, which leaves it without a summary, and
// force-continue then treats the call as unknown
int FP_deref_after_qualified_call_ok(Receiver& receiver, const AlwaysThrows& a) {
  receiver.Receiver::run(a);
  int* p = nullptr;
  return *p;
}

} // namespace force_continue_virtual
