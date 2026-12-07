/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>

#include "fixture.h"

std::mutex existing_mutex;
std::mutex new_mutex;

void existing_bad() {
  existing_mutex.lock();
  existing_mutex.lock();
  existing_mutex.unlock();
  existing_mutex.unlock();
}
