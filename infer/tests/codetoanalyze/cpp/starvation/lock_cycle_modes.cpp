/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Lock-order cycles of three locks, some of them held in shared mode. Readers sharing a lock do
// not wait for each other, so a cycle closes only when each side holds its lock in a mode that
// excludes the mode in which the next side acquires it, and a lock common to two sides serialises
// them only when their two holds exclude each other.

#include <mutex>
#include <shared_mutex>

namespace lock_cycle_modes {

void work();

// M1: three readers. Every acquisition is shared, so none of them waits for another.
std::shared_mutex a1, b1, c1;

void read_a1_then_b1_ok() {
  std::shared_lock<std::shared_mutex> la(a1);
  std::shared_lock<std::shared_mutex> lb(b1);
  work();
}

void read_b1_then_c1_ok() {
  std::shared_lock<std::shared_mutex> lb(b1);
  std::shared_lock<std::shared_mutex> lc(c1);
  work();
}

void read_c1_then_a1_ok() {
  std::shared_lock<std::shared_mutex> lc(c1);
  std::shared_lock<std::shared_mutex> la(a1);
  work();
}

// M2: the same readers through lock_shared() and unlock_shared().
std::shared_mutex a2, b2, c2;

void lock_shared_a2_then_b2_ok() {
  a2.lock_shared();
  b2.lock_shared();
  work();
  b2.unlock_shared();
  a2.unlock_shared();
}

void lock_shared_b2_then_c2_ok() {
  b2.lock_shared();
  c2.lock_shared();
  work();
  c2.unlock_shared();
  b2.unlock_shared();
}

void lock_shared_c2_then_a2_ok() {
  c2.lock_shared();
  a2.lock_shared();
  work();
  a2.unlock_shared();
  c2.unlock_shared();
}

// M3: three writers of shared mutexes. Every acquisition is exclusive, so the cycle closes.
std::shared_mutex a3, b3, c3;

void write_a3_then_b3_bad() {
  std::unique_lock<std::shared_mutex> la(a3);
  std::unique_lock<std::shared_mutex> lb(b3);
  work();
}

void write_b3_then_c3_bad() {
  std::unique_lock<std::shared_mutex> lb(b3);
  std::unique_lock<std::shared_mutex> lc(c3);
  work();
}

void write_c3_then_a3_bad() {
  std::unique_lock<std::shared_mutex> lc(c3);
  std::unique_lock<std::shared_mutex> la(a3);
  work();
}

// M4: each side reads one lock and then writes the next. A writer waits for the reader holding
// the lock, so the cycle closes.
std::shared_mutex a4, b4, c4;

void read_a4_then_write_b4_bad() {
  std::shared_lock<std::shared_mutex> la(a4);
  std::unique_lock<std::shared_mutex> lb(b4);
  work();
}

void read_b4_then_write_c4_bad() {
  std::shared_lock<std::shared_mutex> lb(b4);
  std::unique_lock<std::shared_mutex> lc(c4);
  work();
}

void read_c4_then_write_a4_bad() {
  std::shared_lock<std::shared_mutex> lc(c4);
  std::unique_lock<std::shared_mutex> la(a4);
  work();
}

// M5: b5 is only read, both where it is held and where it is acquired, so that step never waits
// and the cycle cannot close.
std::shared_mutex a5, b5, c5;

void write_a5_then_read_b5_ok() {
  std::unique_lock<std::shared_mutex> la(a5);
  std::shared_lock<std::shared_mutex> lb(b5);
  work();
}

void read_b5_then_write_c5_ok() {
  std::shared_lock<std::shared_mutex> lb(b5);
  std::unique_lock<std::shared_mutex> lc(c5);
  work();
}

void write_c5_then_write_a5_ok() {
  std::unique_lock<std::shared_mutex> lc(c5);
  std::unique_lock<std::shared_mutex> la(a5);
  work();
}

// M6: all three sides read one outer lock, which does not keep them apart, so the exclusive cycle
// inside it closes.
std::shared_mutex readers6;
std::mutex a6, b6, c6;

void read_gate_a6_then_b6_bad() {
  std::shared_lock<std::shared_mutex> lr(readers6);
  std::lock_guard<std::mutex> la(a6);
  std::lock_guard<std::mutex> lb(b6);
  work();
}

void read_gate_b6_then_c6_bad() {
  std::shared_lock<std::shared_mutex> lr(readers6);
  std::lock_guard<std::mutex> lb(b6);
  std::lock_guard<std::mutex> lc(c6);
  work();
}

void read_gate_c6_then_a6_bad() {
  std::shared_lock<std::shared_mutex> lr(readers6);
  std::lock_guard<std::mutex> lc(c6);
  std::lock_guard<std::mutex> la(a6);
  work();
}

// M7: one side writes the outer lock that the two others read, so it never runs alongside them
// and the cycle cannot close.
std::shared_mutex readers7;
std::mutex a7, b7, c7;

void write_gate_a7_then_b7_ok() {
  std::unique_lock<std::shared_mutex> lw(readers7);
  std::lock_guard<std::mutex> la(a7);
  std::lock_guard<std::mutex> lb(b7);
  work();
}

void read_gate_b7_then_c7_ok() {
  std::shared_lock<std::shared_mutex> lr(readers7);
  std::lock_guard<std::mutex> lb(b7);
  std::lock_guard<std::mutex> lc(c7);
  work();
}

void read_gate_c7_then_a7_ok() {
  std::shared_lock<std::shared_mutex> lr(readers7);
  std::lock_guard<std::mutex> lc(c7);
  std::lock_guard<std::mutex> la(a7);
  work();
}

// M8: a generic guard locks a lockable that is not a built-in lock type through its own lock(),
// here a shared one, so the guard tells nothing about the mode and the readers stay silent.
struct ReadAdapter {
  std::shared_mutex m;
  void lock() { m.lock_shared(); }
  void unlock() { m.unlock_shared(); }
};

ReadAdapter a8, b8, c8;

void adapted_read_a8_then_b8_ok() {
  std::lock_guard<ReadAdapter> la(a8);
  std::lock_guard<ReadAdapter> lb(b8);
  work();
}

void adapted_read_b8_then_c8_ok() {
  std::lock_guard<ReadAdapter> lb(b8);
  std::lock_guard<ReadAdapter> lc(c8);
  work();
}

void adapted_read_c8_then_a8_ok() {
  std::lock_guard<ReadAdapter> lc(c8);
  std::lock_guard<ReadAdapter> la(a8);
  work();
}

// M9: the same through an exclusive lock(). This cycle can deadlock, but the guard still tells
// nothing about the mode, and a lock taken in an unknown mode joins no cycle.
struct WriteAdapter {
  std::shared_mutex m;
  void lock() { m.lock(); }
  void unlock() { m.unlock(); }
};

WriteAdapter a9, b9, c9;

void FN_adapted_write_a9_then_b9_bad() {
  std::lock_guard<WriteAdapter> la(a9);
  std::lock_guard<WriteAdapter> lb(b9);
  work();
}

void FN_adapted_write_b9_then_c9_bad() {
  std::lock_guard<WriteAdapter> lb(b9);
  std::lock_guard<WriteAdapter> lc(c9);
  work();
}

void FN_adapted_write_c9_then_a9_bad() {
  std::lock_guard<WriteAdapter> lc(c9);
  std::lock_guard<WriteAdapter> la(a9);
  work();
}

// M10: a10 -> b10 is taken as writer then reader on one path and as reader then writer on the
// other. The first closes a10 -> b10 -> c10 -> a10, the second a10 -> b10 -> d10 -> a10, but both
// paths are one critical pair whose modes are then unknown, so neither cycle is reported.
std::shared_mutex a10, b10;
std::mutex c10, d10;

void FN_take_a10_then_b10_in_either_mode_bad(bool writer) {
  if (writer) {
    a10.lock();
    b10.lock_shared();
    b10.unlock_shared();
    a10.unlock();
  } else {
    a10.lock_shared();
    b10.lock();
    b10.unlock();
    a10.unlock_shared();
  }
}

void FN_take_b10_then_c10_bad() {
  b10.lock();
  c10.lock();
  c10.unlock();
  b10.unlock();
}

void FN_take_c10_then_read_a10_bad() {
  c10.lock();
  a10.lock_shared();
  a10.unlock_shared();
  c10.unlock();
}

void FN_read_b10_then_d10_bad() {
  b10.lock_shared();
  d10.lock();
  d10.unlock();
  b10.unlock_shared();
}

void FN_take_d10_then_a10_bad() {
  d10.lock();
  a10.lock();
  a10.unlock();
  d10.unlock();
}

// M11: each step of the cycle a11 -> b11 -> c11 -> a11 writes one lock and reads the next, so the
// cycle closes. A reader taking each pair of locks in reverse order is reported with that step as
// an inversion, as the pairwise check does not tell modes apart, although two readers never wait
// for each other. Those inversions must not hide the cycle.
std::shared_mutex a11, b11, c11;

void FP_read_b11_then_a11_ok() {
  b11.lock_shared();
  a11.lock_shared();
  a11.unlock_shared();
  b11.unlock_shared();
}

void FP_read_c11_then_b11_ok() {
  c11.lock_shared();
  b11.lock_shared();
  b11.unlock_shared();
  c11.unlock_shared();
}

void FP_read_a11_then_c11_ok() {
  a11.lock_shared();
  c11.lock_shared();
  c11.unlock_shared();
  a11.unlock_shared();
}

void write_a11_then_read_b11_bad() {
  a11.lock();
  b11.lock_shared();
  b11.unlock_shared();
  a11.unlock();
}

void write_b11_then_read_c11_bad() {
  b11.lock();
  c11.lock_shared();
  c11.unlock_shared();
  b11.unlock();
}

void write_c11_then_read_a11_bad() {
  c11.lock();
  a11.lock_shared();
  a11.unlock_shared();
  c11.unlock();
}

} // namespace lock_cycle_modes
