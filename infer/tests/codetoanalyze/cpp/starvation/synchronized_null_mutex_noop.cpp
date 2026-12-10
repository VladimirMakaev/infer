/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "synchronized_null_mutex_noop.h"

namespace synchronized_null_mutex {

void OutOfLineNoopMutex::lock() {}

void OutOfLineNoopMutex::unlock() {}

} // namespace synchronized_null_mutex
