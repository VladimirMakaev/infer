/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// See pool.h. This file is not analyzed in this test, so nothing is reported
// here.

#include "pool.h"

namespace changed_files {

void Pool::restart() { stop_locked(); }

void Pool::stop_locked() {
  std::lock_guard<std::mutex> l(m_);
  drain();
}

void Pool::drain() { std::lock_guard<std::mutex> l(m_); }

void Pool::flush() {
  std::lock_guard<std::mutex> l(flush_m_);
  write_back();
}

void Pool::write_back() { std::lock_guard<std::mutex> l(flush_m_); }

int Link::state() {
  ensure();
  return state_;
}

void Link::enable() {
  std::lock_guard<std::recursive_mutex> al(al_);
  ensure();
}

void Link::ensure() {
  std::lock_guard<std::mutex> rr(rereg_);
  if (!connected_) {
    std::lock_guard<std::recursive_mutex> al(al_);
    connected_ = true;
  }
}

} // namespace changed_files
