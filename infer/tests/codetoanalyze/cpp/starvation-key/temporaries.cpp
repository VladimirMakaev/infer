/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>

// Each reference binds its own temporary, which lives as long as the program:
// two mutexes, whose temporaries are named alike. Their two self deadlocks
// have two hashes.
std::mutex&& first_temporary_ref = std::mutex{};
std::mutex&& second_temporary_ref = std::mutex{};

void first_temporary_relock_bad() {
  first_temporary_ref.lock();
  first_temporary_ref.lock();
  first_temporary_ref.unlock();
  first_temporary_ref.unlock();
}

void second_temporary_relock_bad() {
  second_temporary_ref.lock();
  second_temporary_ref.lock();
  second_temporary_ref.unlock();
  second_temporary_ref.unlock();
}

void temporary_lock_once_ok() {
  first_temporary_ref.lock();
  first_temporary_ref.unlock();
}
