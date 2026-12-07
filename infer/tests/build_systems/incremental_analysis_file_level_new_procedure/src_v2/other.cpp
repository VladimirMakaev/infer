/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>

std::mutex other_mutex;
std::mutex added_mutex;

void other_existing_bad() {
  other_mutex.lock();
  other_mutex.lock();
  other_mutex.unlock();
  other_mutex.unlock();
}

// new procedures, on which no summary depends
void added_bad() {
  added_mutex.lock();
  added_mutex.lock();
  added_mutex.unlock();
  added_mutex.unlock();
}

void added_ok() {
  added_mutex.lock();
  added_mutex.unlock();
}
