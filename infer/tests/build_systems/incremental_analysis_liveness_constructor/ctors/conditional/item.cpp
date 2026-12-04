/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "item.h"

int events;

// built with ENABLE_EVENT=0: empty after preprocessing only
Item::Item() {
#if ENABLE_EVENT
  ++events;
#endif
}
