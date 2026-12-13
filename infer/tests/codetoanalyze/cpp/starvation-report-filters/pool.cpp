/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// See pool.h. --report-block-list-path-regex filters out the reports of this
// file.

#include "pool.h"

namespace report_filters {

void Pool::restart() {
  stop_locked();
  running_ = true;
}

void Pool::stop_locked() {
  std::lock_guard<std::mutex> l(m_);
  drain();
}

void Pool::drain() {
  std::lock_guard<std::mutex> l(m_);
  running_ = false;
}

void Flusher::flush() {
  std::lock_guard<std::mutex> l(m_);
  write_back();
}

void Flusher::write_back() {
  std::lock_guard<std::mutex> l(m_);
  pending_ = 0;
}

void Gate::ab() { ab_locked(); }

void Gate::ba() { ba_locked(); }

void Gate::ab_locked() {
  std::lock_guard<std::mutex> a(a_);
  std::lock_guard<std::mutex> b(b_);
}

void Gate::ba_locked() {
  std::lock_guard<std::mutex> b(b_);
  std::lock_guard<std::mutex> a(a_);
}

} // namespace report_filters
