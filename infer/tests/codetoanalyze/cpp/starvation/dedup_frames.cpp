/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// See dedup_frames.h. Each deadlock below is reported once, here.

#include "dedup_frames.h"

namespace dedup_frames {

int Link::state_bad() {
  ensure();
  return state_;
}

void Link::enable_bad() {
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

// one report for m_ here, under the destructor's name (restart_bad's too)
Pool::~Pool() { stop_locked(); }

void Pool::restart_bad() {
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

// reported here, under the destructor's own name
Closer::~Closer() {
  std::lock_guard<std::mutex> l(m_);
  flush();
}

void Closer::flush() {
  std::lock_guard<std::mutex> l(m_);
  pending_ = 0;
}

void Account::forward(Account& other) { hold_both(other); }

void Account::hold_both(Account& other) {
  std::lock_guard<std::mutex> mine(m_);
  std::lock_guard<std::mutex> theirs(other.m_);
}

} // namespace dedup_frames
