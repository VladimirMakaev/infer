/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A deadlock is reported once per file and pair of locks, at its earliest
// site. This directory analyses this file with deadlock_key_peer.cpp;
// ../starvation-key-without-peer analyses it alone, so the sites that re-lock
// only through the peer file have no deadlock there and a later site reports
// it. The hash of each report must be the same in both directories: it is made
// of the file and the locks, not of the site that happens to represent them.

#include "deadlock_key.h"

namespace deadlock_key {

// reported here with the peer, and at relock_here_bad without it
void Hooks::relock_through_peer_bad() {
  std::lock_guard<std::mutex> guard(mu_);
  relock_in_peer();
}

void Hooks::relock_here() { std::lock_guard<std::mutex> guard(mu_); }

void Hooks::relock_here_bad() {
  std::lock_guard<std::mutex> guard(mu_);
  relock_here();
}

void Hooks::released_before_peer_ok() {
  { std::lock_guard<std::mutex> guard(mu_); }
  relock_in_peer();
}

// the inversion of p_ and q_ is reported here with the peer, and at
// p_then_q_bad without it
void Hooks::p_then_q_through_peer_bad() {
  std::lock_guard<std::mutex> guard(p_);
  take_q_in_peer();
}

void Hooks::p_then_q_bad() {
  std::lock_guard<std::mutex> first(p_);
  std::lock_guard<std::mutex> second(q_);
}

void Hooks::q_then_p_bad() {
  std::lock_guard<std::mutex> first(q_);
  std::lock_guard<std::mutex> second(p_);
}

// two inversions sharing a_ are two findings, with two hashes
void Hooks::a_then_b_bad() {
  std::lock_guard<std::mutex> first(a_);
  std::lock_guard<std::mutex> second(b_);
}

void Hooks::b_then_a_bad() {
  std::lock_guard<std::mutex> first(b_);
  std::lock_guard<std::mutex> second(a_);
}

void Hooks::a_then_c_bad() {
  std::lock_guard<std::mutex> first(a_);
  std::lock_guard<std::mutex> second(c_);
}

void Hooks::c_then_a_bad() {
  std::lock_guard<std::mutex> first(c_);
  std::lock_guard<std::mutex> second(a_);
}

// self deadlocks inside this file: reported with and without the peer, one
// finding and one hash per field
void Hooks::take_x() { std::lock_guard<std::mutex> guard(x_); }

void Hooks::take_y() { std::lock_guard<std::mutex> guard(y_); }

void Hooks::relock_x_bad() {
  std::lock_guard<std::mutex> guard(x_);
  take_x();
}

void Hooks::relock_y_bad() {
  std::lock_guard<std::mutex> guard(y_);
  take_y();
}

// a lock passed as an argument is the same lock whatever the parameter is
// called: reported at the first function with the peer, at the second without
void relock_argument_through_peer_bad(std::mutex& first) {
  std::lock_guard<std::mutex> guard(first);
  relock_argument_in_peer(first);
}

void relock_argument(std::mutex& m) { std::lock_guard<std::mutex> guard(m); }

void relock_argument_here_bad(std::mutex& second) {
  std::lock_guard<std::mutex> guard(second);
  relock_argument(second);
}

// digits in the names of two locks still make two findings, with two hashes
void Hooks::take_line1() { std::lock_guard<std::mutex> guard(line1); }

void Hooks::take_line2() { std::lock_guard<std::mutex> guard(line2); }

void Hooks::relock_line1_bad() {
  std::lock_guard<std::mutex> guard(line1);
  take_line1();
}

void Hooks::relock_line2_bad() {
  std::lock_guard<std::mutex> guard(line2);
  take_line2();
}

// a lock passed by pointer is not the one passed by reference above: another
// finding, with another hash
void relock_pointer(std::mutex* m) { std::lock_guard<std::mutex> guard(*m); }

void relock_pointer_argument_bad(std::mutex* m) {
  std::lock_guard<std::mutex> guard(*m);
  relock_pointer(m);
}

} // namespace deadlock_key
