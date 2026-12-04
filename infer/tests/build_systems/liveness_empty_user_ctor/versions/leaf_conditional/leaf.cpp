/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "common.h"

Wrapped::Wrapped() {
  struct Value {
    Value() {
#if 0
      externally_observable_operation();
#endif
    }
  };
  Value v;
  payload = 4;
}
