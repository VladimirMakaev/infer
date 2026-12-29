/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Lock-order cycles of three locks. No two functions of a cycle take the same two locks in
// reverse orders, yet three threads running them can each hold one lock and wait for the next.
// One row is expected per cycle, at its earliest participant, with one trace per participant.
// Every shape has locks of its own, because deadlocks are grouped per file and lock set.

#include <mutex>

namespace lock_cycles {

void work();

// C1: three free functions over globals.
std::mutex a1, b1, c1;

void cycle_a1_then_b1_bad() {
  std::lock_guard<std::mutex> la(a1);
  std::lock_guard<std::mutex> lb(b1);
  work();
}

void cycle_b1_then_c1_bad() {
  std::lock_guard<std::mutex> lb(b1);
  std::lock_guard<std::mutex> lc(c1);
  work();
}

void cycle_c1_then_a1_bad() {
  std::lock_guard<std::mutex> lc(c1);
  std::lock_guard<std::mutex> la(a1);
  work();
}

// C2: the same cycle over three fields of one object.
class ThreeMembers {
 public:
  void a_then_b_bad() {
    std::lock_guard<std::mutex> la(a_);
    std::lock_guard<std::mutex> lb(b_);
    work();
  }

  void b_then_c_bad() {
    std::lock_guard<std::mutex> lb(b_);
    std::lock_guard<std::mutex> lc(c_);
    work();
  }

  void c_then_a_bad() {
    std::lock_guard<std::mutex> lc(c_);
    std::lock_guard<std::mutex> la(a_);
    work();
  }

 private:
  std::mutex a_, b_, c_;
};

// C3: the second lock of each step is taken by a helper the lock is passed to.
std::mutex a3, b3, c3;

void lock_and_work(std::mutex& m) {
  std::lock_guard<std::mutex> l(m);
  work();
}

void helper_a3_then_b3_bad() {
  std::lock_guard<std::mutex> la(a3);
  lock_and_work(b3);
}

void helper_b3_then_c3_bad() {
  std::lock_guard<std::mutex> lb(b3);
  lock_and_work(c3);
}

void helper_c3_then_a3_bad() {
  std::lock_guard<std::mutex> lc(c3);
  lock_and_work(a3);
}

// C4: an ordinary inverted pair, reported as before, and not as a cycle.
std::mutex x4, y4;

void pair_x4_then_y4_bad() {
  std::lock_guard<std::mutex> lx(x4);
  std::lock_guard<std::mutex> ly(y4);
  work();
}

void pair_y4_then_x4_bad() {
  std::lock_guard<std::mutex> ly(y4);
  std::lock_guard<std::mutex> lx(x4);
  work();
}

// C5: an inverted pair p5/q5 next to the cycle q5 -> r5 -> p5. Fixing the pair leaves three
// threads that still deadlock, so there are two rows: the inversion and the cycle.
std::mutex p5, q5, r5;

void p5_then_q5_bad() {
  std::lock_guard<std::mutex> lp(p5);
  std::lock_guard<std::mutex> lq(q5);
  work();
}

void q5_then_p5_bad() {
  std::lock_guard<std::mutex> lq(q5);
  std::lock_guard<std::mutex> lp(p5);
  work();
}

void q5_then_r5_bad() {
  std::lock_guard<std::mutex> lq(q5);
  std::lock_guard<std::mutex> lr(r5);
  work();
}

void r5_then_p5_bad() {
  std::lock_guard<std::mutex> lr(r5);
  std::lock_guard<std::mutex> lp(p5);
  work();
}

// C6: all three steps of a cycle under one outer lock: they never overlap.
std::mutex outer6, a6, b6, c6;

void gated_a6_then_b6_ok() {
  std::lock_guard<std::mutex> lo(outer6);
  std::lock_guard<std::mutex> la(a6);
  std::lock_guard<std::mutex> lb(b6);
}

void gated_b6_then_c6_ok() {
  std::lock_guard<std::mutex> lo(outer6);
  std::lock_guard<std::mutex> lb(b6);
  std::lock_guard<std::mutex> lc(c6);
}

void gated_c6_then_a6_ok() {
  std::lock_guard<std::mutex> lo(outer6);
  std::lock_guard<std::mutex> lc(c6);
  std::lock_guard<std::mutex> la(a6);
}

// C7: two of the three steps share an outer lock, so those two never run at once and the cycle
// cannot close.
std::mutex outer7, a7, b7, c7;

void partly_gated_a7_then_b7_ok() {
  std::lock_guard<std::mutex> lo(outer7);
  std::lock_guard<std::mutex> la(a7);
  std::lock_guard<std::mutex> lb(b7);
}

void partly_gated_b7_then_c7_ok() {
  std::lock_guard<std::mutex> lo(outer7);
  std::lock_guard<std::mutex> lb(b7);
  std::lock_guard<std::mutex> lc(c7);
}

void ungated_c7_then_a7_ok() {
  std::lock_guard<std::mutex> lc(c7);
  std::lock_guard<std::mutex> la(a7);
}

// C8: one consistent order a8 < b8 < c8, no cycle.
std::mutex a8, b8, c8;

void ordered_a8_then_b8_ok() {
  std::lock_guard<std::mutex> la(a8);
  std::lock_guard<std::mutex> lb(b8);
}

void ordered_b8_then_c8_ok() {
  std::lock_guard<std::mutex> lb(b8);
  std::lock_guard<std::mutex> lc(c8);
}

void ordered_a8_then_c8_ok() {
  std::lock_guard<std::mutex> la(a8);
  std::lock_guard<std::mutex> lc(c8);
}

// C9: a9 is released before b9 is taken, so there is no a9 -> b9 order and no cycle.
std::mutex a9, b9, c9;

void released_a9_before_b9_ok() {
  a9.lock();
  work();
  a9.unlock();
  std::lock_guard<std::mutex> lb(b9);
}

void step_b9_then_c9_ok() {
  std::lock_guard<std::mutex> lb(b9);
  std::lock_guard<std::mutex> lc(c9);
}

void step_c9_then_a9_ok() {
  std::lock_guard<std::mutex> lc(c9);
  std::lock_guard<std::mutex> la(a9);
}

// C10: the C1 shape reached again from two callers of one participant: still one row, at the
// earliest participant, and none for the callers.
std::mutex a10, b10, c10;

void reached_a10_then_b10_bad() {
  std::lock_guard<std::mutex> la(a10);
  std::lock_guard<std::mutex> lb(b10);
  work();
}

void reached_b10_then_c10_bad() {
  std::lock_guard<std::mutex> lb(b10);
  std::lock_guard<std::mutex> lc(c10);
  work();
}

void reached_c10_then_a10_bad() {
  std::lock_guard<std::mutex> lc(c10);
  std::lock_guard<std::mutex> la(a10);
  work();
}

void first_caller_of_a10_step_ok() { reached_a10_then_b10_bad(); }

void second_caller_of_a10_step_ok() { reached_a10_then_b10_bad(); }

// C11: a cycle of four locks. Only cycles of three locks are searched.
std::mutex a11, b11, c11, d11;

void FN_four_cycle_a11_then_b11_bad() {
  std::lock_guard<std::mutex> la(a11);
  std::lock_guard<std::mutex> lb(b11);
}

void FN_four_cycle_b11_then_c11_bad() {
  std::lock_guard<std::mutex> lb(b11);
  std::lock_guard<std::mutex> lc(c11);
}

void FN_four_cycle_c11_then_d11_bad() {
  std::lock_guard<std::mutex> lc(c11);
  std::lock_guard<std::mutex> ld(d11);
}

void FN_four_cycle_d11_then_a11_bad() {
  std::lock_guard<std::mutex> ld(d11);
  std::lock_guard<std::mutex> la(a11);
}

// C12: three objects linked in a ring, each locking its own mutex and then its successor's. Each
// step names the next lock through a pointer field, so tying it to the next step's own mutex
// needs a may-alias identification, and cycles are only closed through exact lock identities.
struct Third;

struct First {
  void FN_ring_lock_self_then_next_bad();
  std::mutex mutex;
  struct Second* next;
};

struct Second {
  void FN_ring_lock_self_then_next_bad();
  std::mutex mutex;
  Third* next;
};

struct Third {
  void FN_ring_lock_self_then_next_bad();
  std::mutex mutex;
  First* next;
};

void First::FN_ring_lock_self_then_next_bad() {
  std::lock_guard<std::mutex> l1(mutex);
  std::lock_guard<std::mutex> l2(next->mutex);
}

void Second::FN_ring_lock_self_then_next_bad() {
  std::lock_guard<std::mutex> l1(mutex);
  std::lock_guard<std::mutex> l2(next->mutex);
}

void Third::FN_ring_lock_self_then_next_bad() {
  std::lock_guard<std::mutex> l1(mutex);
  std::lock_guard<std::mutex> l2(next->mutex);
}

// C13: one step only tries its second lock, and a failed try does not wait.
std::mutex a13, b13, c13;

void try_a13_then_b13_ok() {
  std::lock_guard<std::mutex> la(a13);
  if (b13.try_lock()) {
    work();
    b13.unlock();
  }
}

void step_b13_then_c13_ok() {
  std::lock_guard<std::mutex> lb(b13);
  std::lock_guard<std::mutex> lc(c13);
}

void step_c13_then_a13_ok() {
  std::lock_guard<std::mutex> lc(c13);
  std::lock_guard<std::mutex> la(a13);
}

// C14: every order between a14, b14 and c14 is inverted somewhere. The three inversions are
// reported, and the two cycles made of their sides are not reported again.
std::mutex a14, b14, c14;

void inverted_a14_then_b14_bad() {
  std::lock_guard<std::mutex> la(a14);
  std::lock_guard<std::mutex> lb(b14);
}

void inverted_b14_then_a14_bad() {
  std::lock_guard<std::mutex> lb(b14);
  std::lock_guard<std::mutex> la(a14);
}

void inverted_b14_then_c14_bad() {
  std::lock_guard<std::mutex> lb(b14);
  std::lock_guard<std::mutex> lc(c14);
}

void inverted_c14_then_b14_bad() {
  std::lock_guard<std::mutex> lc(c14);
  std::lock_guard<std::mutex> lb(b14);
}

void inverted_c14_then_a14_bad() {
  std::lock_guard<std::mutex> lc(c14);
  std::lock_guard<std::mutex> la(a14);
}

void inverted_a14_then_c14_bad() {
  std::lock_guard<std::mutex> la(a14);
  std::lock_guard<std::mutex> lc(c14);
}

} // namespace lock_cycles
