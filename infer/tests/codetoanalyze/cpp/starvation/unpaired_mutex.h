/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

#include <pthread.h>

namespace pthread {

// made recursive by its constructor in recursive_mutex.cpp, but declared in a
// header that no source file is named after
struct NestedUnpairedRaw {
  pthread_mutex_t mutex;
};

class NestedUnpairedMutex {
 public:
  NestedUnpairedMutex();
  void lock() { pthread_mutex_lock(&raw_.mutex); }
  void unlock() { pthread_mutex_unlock(&raw_.mutex); }

 private:
  NestedUnpairedRaw raw_;
};

} // namespace pthread
