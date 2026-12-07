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

// the first body of [Left::left()]: no summary depends on it, as it does not decide Pulse's answer
// for [Both]
void Left::left() {
  new_mutex.lock();
  new_mutex.lock();
  new_mutex.unlock();
  new_mutex.unlock();
}
