/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "fixture.h"

struct LeftChild : Left {
  void left() override;
};

struct RightChild : Right {
  void right() override;
};

void Right::right() {}

// Pulse asks whether [Both] inherits an overridden method: yes, [Right::right()], whatever the
// other base does
int construct_both_ok() {
  Both local;
  return 0;
}
