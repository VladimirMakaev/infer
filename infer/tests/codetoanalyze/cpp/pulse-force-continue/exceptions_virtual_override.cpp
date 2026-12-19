/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "exceptions_virtual.h"

namespace force_continue_virtual {

struct ReturningReceiver : Receiver {
  void run(const AlwaysThrows& a) override;
};

void ReturningReceiver::run(const AlwaysThrows& a) {}

} // namespace force_continue_virtual
