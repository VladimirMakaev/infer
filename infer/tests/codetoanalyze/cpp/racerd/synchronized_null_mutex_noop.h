/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

namespace synchronized_null_mutex {

// a no-op mutex whose methods are defined in synchronized_null_mutex_noop.cpp
struct OutOfLineNoopMutex {
  void lock();
  void unlock();
};

} // namespace synchronized_null_mutex
