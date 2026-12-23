/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <mutex>
#include <pthread.h>

// A procedure that gives up a lock its caller holds and takes it back leaves the caller holding the
// lock once, as before the call. One class per case: deadlocks are grouped per canonical lock.
namespace retake_released_lock {

void work();
void* alloc();
void may_throw();

// a non-recursive mutex through the "lock-model" entry in this directory's .inferconfig
class ConfiguredMutex {
 public:
  void lock();
  void unlock();
};

// send() may return before giving the lock up, so it does not end holding it on every path
class SendFromLambda {
 public:
  int lambda_send_ok(bool start) {
    const int r = [&] {
      if (start) {
        return send(1);
      }
      return send(2);
    }();
    return r;
  }

 private:
  int send_buffer() {
    m_.unlock();
    work();
    m_.lock();
    return 0;
  }

  int send(int type) {
    if (type == 0) {
      return -1;
    }
    m_.unlock();
    void* b = alloc();
    m_.lock();
    if (b == nullptr) {
      return type;
    }
    return send_buffer();
  }

  std::mutex m_;
};

class SendFromMethod {
 public:
  int method_send_ok() { return send(1); }

 private:
  int send_buffer() {
    m_.unlock();
    work();
    m_.lock();
    return 0;
  }

  int send(int type) {
    if (type == 0) {
      return -1;
    }
    m_.unlock();
    void* b = alloc();
    m_.lock();
    if (b == nullptr) {
      return type;
    }
    return send_buffer();
  }

  std::mutex m_;
};

class RetakeThenRelockingHelper {
 public:
  int early_return_ok(int type) {
    if (type == 0) {
      return -1;
    }
    m_.unlock();
    work();
    m_.lock();
    relock();
    return 0;
  }

 private:
  void relock() {
    m_.unlock();
    work();
    m_.lock();
  }

  std::mutex m_;
};

class RetakeThroughLockingCallee {
 public:
  int early_return_ok(int type) {
    if (type == 0) {
      return -1;
    }
    m_.unlock();
    work();
    m_.lock();
    relock();
    return 0;
  }

 private:
  void take() { m_.lock(); }

  void relock() {
    m_.unlock();
    work();
    take();
  }

  std::mutex m_;
};

class HolderCallsRelock {
 public:
  void holder_ok() {
    std::lock_guard<std::mutex> l(m_);
    relock();
  }

  void lock_after_holder_ok(bool skip) {
    if (skip) {
      return;
    }
    holder_ok();
    std::lock_guard<std::mutex> l(m_);
  }

 private:
  void relock() {
    m_.unlock();
    work();
    m_.lock();
  }

  std::mutex m_;
};

// a reference cannot be rebound, so it names the same mutex at the unlock and at the lock
class RelockThroughReference {
 public:
  explicit RelockThroughReference(std::mutex& m) : m_(m) {}

  void holder_ok(bool skip) {
    if (skip) {
      return;
    }
    std::lock_guard<std::mutex> l(m_);
    relock();
  }

 private:
  void relock() {
    m_.unlock();
    work();
    m_.lock();
  }

  std::mutex& m_;
};

class RelockInLoop {
 public:
  void holder_ok(bool skip) {
    if (skip) {
      return;
    }
    std::lock_guard<std::mutex> l(m_);
    wait_until_ready();
  }

 private:
  void wait_until_ready() {
    while (!ready_) {
      m_.unlock();
      work();
      m_.lock();
    }
  }

  std::mutex m_;
  bool ready_;
};

// the helper takes the lock without giving it up first
class TakeWithoutRelease {
 public:
  void take_while_held_bad() {
    std::lock_guard<std::mutex> l(m_);
    take();
    m_.unlock();
  }

 private:
  void take() { m_.lock(); }

  std::mutex m_;
};

// the helper gives the lock up on one path only, the other one takes it while held
class ReleaseOnOnePath {
 public:
  void maybe_release_bad(bool b) {
    std::lock_guard<std::mutex> l(m_);
    maybe_release_then_take(b);
    m_.unlock();
  }

 private:
  void maybe_release_then_take(bool b) {
    if (b) {
      m_.unlock();
    }
    m_.lock();
  }

  std::mutex m_;
};

// one path gives the lock up and takes it back, the other one takes it while held
class RetakeOnOnePath {
 public:
  void mixed_paths_bad(bool b) {
    std::lock_guard<std::mutex> l(m_);
    retake_or_take(b);
    m_.unlock();
  }

 private:
  void retake_or_take(bool b) {
    if (b) {
      m_.unlock();
      work();
      m_.lock();
    } else {
      m_.lock();
    }
  }

  std::mutex m_;
};

// both paths take the recursive mutex back, one of them takes it once more and then gives one hold
// up: there the caller still holds [a_] when it takes [b_]
class MixedDepth {
 public:
  void order_ab_bad(bool add) {
    a_.lock();
    take_then_release(add);
    b_.lock();
    b_.unlock();
    if (add) {
      a_.unlock();
    }
  }

  void order_ba_bad() {
    std::lock_guard<std::mutex> b(b_);
    std::lock_guard<std::recursive_mutex> a(a_);
  }

 private:
  void take_then_release(bool add) {
    a_.unlock();
    a_.lock();
    if (add) {
      a_.lock();
    }
    a_.unlock();
  }

  std::recursive_mutex a_;
  std::mutex b_;
};

// the same helper, but both orders of [a_] and [b_] are taken under [gate_]
class MixedDepthGate {
 public:
  void order_ab_ok(bool add) {
    gate_.lock();
    take_then_release(add);
    if (!add) {
      return;
    }
    {
      std::lock_guard<std::mutex> a(a_);
      std::lock_guard<std::mutex> b(b_);
    }
    gate_.unlock();
  }

  void order_ba_ok() {
    std::lock_guard<std::recursive_mutex> gate(gate_);
    std::lock_guard<std::mutex> b(b_);
    std::lock_guard<std::mutex> a(a_);
  }

 private:
  void take_then_release(bool add) {
    gate_.unlock();
    gate_.lock();
    if (add) {
      gate_.lock();
    }
    gate_.unlock();
  }

  std::recursive_mutex gate_;
  std::mutex a_;
  std::mutex b_;
};

// an exception thrown before the unlock is caught, so the lock is then taken while held
class CatchSkipsRelease {
 public:
  void caught_before_release_bad() {
    std::lock_guard<std::mutex> l(m_);
    release_then_take();
    m_.unlock();
  }

 private:
  void release_then_take() {
    try {
      may_throw();
      m_.unlock();
    } catch (...) {
    }
    m_.lock();
  }

  std::mutex m_;
};

// as above, but the exception is caught in a callee that gives the lock up
class CalleeCatchSkipsRelease {
 public:
  void caught_in_callee_bad() {
    std::lock_guard<std::mutex> l(m_);
    retake();
    m_.unlock();
  }

 private:
  void release() {
    try {
      may_throw();
      m_.unlock();
    } catch (...) {
    }
  }

  void retake() {
    release();
    m_.lock();
  }

  std::mutex m_;
};

// a deferred guard does not own the lock, so destroying it does not give the lock up
class DeferredGuardThenTake {
 public:
  void deferred_guard_bad() {
    std::lock_guard<std::mutex> l(m_);
    destroy_deferred_then_take();
    m_.unlock();
  }

 private:
  void destroy_deferred_then_take() {
    { std::unique_lock<std::mutex> deferred(m_, std::defer_lock); }
    m_.lock();
  }

  std::mutex m_;
};

// the same after the helper took the lock back: the caller still holds it after the call
class DeferredGuardAfterRetake {
 public:
  void take_while_held_bad(bool skip) {
    if (skip) {
      return;
    }
    m_.lock();
    retake();
    m_.lock();
    m_.unlock();
  }

 private:
  void retake() {
    m_.unlock();
    m_.lock();
    std::unique_lock<std::mutex> deferred(m_, std::defer_lock);
  }

  std::mutex m_;
};

// a POSIX unlock of an error-checking mutex the thread does not hold fails and leaves the mutex
// alone, so the lock that follows is a hold of the helper's own
pthread_mutex_t errorcheck_a;
pthread_mutex_t plain_b = PTHREAD_MUTEX_INITIALIZER;

void init_errorcheck_a() {
  pthread_mutexattr_t attr;
  pthread_mutexattr_init(&attr);
  pthread_mutexattr_settype(&attr, PTHREAD_MUTEX_ERRORCHECK);
  pthread_mutex_init(&errorcheck_a, &attr);
}

void take_errorcheck_a() {
  pthread_mutex_unlock(&errorcheck_a);
  pthread_mutex_lock(&errorcheck_a);
}

void posix_order_ab_bad() {
  take_errorcheck_a();
  pthread_mutex_lock(&plain_b);
  pthread_mutex_unlock(&plain_b);
  pthread_mutex_unlock(&errorcheck_a);
}

void posix_order_ba_bad() {
  pthread_mutex_lock(&plain_b);
  pthread_mutex_lock(&errorcheck_a);
  pthread_mutex_unlock(&errorcheck_a);
  pthread_mutex_unlock(&plain_b);
}

// likewise, a configured lock model does not say that an unlock returns only if the thread held
// the mutex
class ConfiguredUnlockMayFail {
 public:
  void order_ab_bad() {
    take_a();
    b_.lock();
    b_.unlock();
    a_.unlock();
  }

  void order_ba_bad() {
    b_.lock();
    a_.lock();
    a_.unlock();
    b_.unlock();
  }

 private:
  void take_a() {
    a_.unlock();
    a_.lock();
  }

  ConfiguredMutex a_;
  std::mutex b_;
};

// the helper may hold the lock itself when it unlocks it, so the lock that follows may be a hold of
// its own: here it is, and the caller then takes the lock while holding it
class ConditionalOwnTake {
 public:
  void double_take_bad(bool skip) {
    if (skip) {
      return;
    }
    take(true);
    m_.lock();
  }

 private:
  void take(bool acquire) {
    if (acquire) {
      m_.lock();
    }
    m_.unlock();
    m_.lock();
  }

  std::mutex m_;
};

// the same helper leaves [a_] held when the caller takes [b_], the reverse of the other order
class ConditionalOwnOrder {
 public:
  void order_ab_bad(bool skip) {
    if (skip) {
      return;
    }
    take(true);
    b_.lock();
    b_.unlock();
    a_.unlock();
  }

  void order_ba_bad() {
    b_.lock();
    a_.lock();
    a_.unlock();
    b_.unlock();
  }

 private:
  void take(bool acquire) {
    if (acquire) {
      a_.lock();
    }
    a_.unlock();
    a_.lock();
  }

  std::mutex a_;
  std::mutex b_;
};

// the helper moves the recursive [gate_] between depths 1 and 2 and leaves it as it found it: the
// caller holds [gate_] throughout, so both orders of [a_] and [b_] are taken under it
class AmplifiedGate {
 public:
  void order_ab_ok() {
    std::lock_guard<std::recursive_mutex> hold(gate_);
    adjust(true);
    a_.lock();
    b_.lock();
    b_.unlock();
    a_.unlock();
  }

  void order_ba_ok() {
    std::lock_guard<std::recursive_mutex> hold(gate_);
    b_.lock();
    a_.lock();
    a_.unlock();
    b_.unlock();
  }

 private:
  void adjust(bool extra) {
    if (extra) {
      gate_.lock();
    }
    gate_.unlock();
    gate_.lock();
    gate_.unlock();
  }

  std::recursive_mutex gate_;
  std::mutex a_;
  std::mutex b_;
};

// the helper takes the recursive [r_] more often than a count is kept for and gives every hold up,
// so its last lock is a hold of its own, which the caller keeps while it takes [b_]
class SaturatedDepth {
 public:
  void order_rb_bad(bool skip) {
    if (skip) {
      return;
    }
    take();
    b_.lock();
    b_.unlock();
    r_.unlock();
  }

  void order_br_bad() {
    b_.lock();
    r_.lock();
    r_.unlock();
    b_.unlock();
  }

 private:
  void take() {
    r_.lock();
    r_.lock();
    r_.lock();
    r_.lock();
    r_.lock();
    r_.lock();
    r_.unlock();
    r_.unlock();
    r_.unlock();
    r_.unlock();
    r_.unlock();
    r_.unlock();
    r_.lock();
  }

  std::recursive_mutex r_;
  std::mutex b_;
};

// the helper holds [a_] through its native handle when it unlocks it, so the lock that follows is a
// hold of its own
class NativeHandleAlias {
 public:
  void order_ab_bad(bool skip) {
    if (skip) {
      return;
    }
    take();
    b_.lock();
    b_.unlock();
    a_.unlock();
  }

  void order_ba_bad() {
    b_.lock();
    a_.lock();
    a_.unlock();
    b_.unlock();
  }

 private:
  void take() {
    pthread_mutex_lock(a_.native_handle());
    a_.unlock();
    a_.lock();
  }

  std::mutex a_;
  std::mutex b_;
};

// the helper rebinds the pointer between the unlock and the lock, through a callee or directly, so
// it takes the second mutex, which the caller then takes again
class RebindInCallee {
 public:
  RebindInCallee() : p_(&first_) {}

  void lock_after_switch_bad(bool skip) {
    if (skip) {
      return;
    }
    first_.lock();
    switch_to_second();
    p_->lock();
    p_->unlock();
  }

 private:
  void switch_to_second() {
    p_->unlock();
    select_second();
    p_->lock();
  }

  void select_second() { p_ = &second_; }

  std::mutex first_;
  std::mutex second_;
  std::mutex* p_;
};

class RebindDirectly {
 public:
  RebindDirectly() : p_(&first_) {}

  void lock_after_switch_bad(bool skip) {
    if (skip) {
      return;
    }
    first_.lock();
    switch_to_second();
    p_->lock();
    p_->unlock();
  }

 private:
  void switch_to_second() {
    p_->unlock();
    p_ = &second_;
    p_->lock();
  }

  std::mutex first_;
  std::mutex second_;
  std::mutex* p_;
};

// the helper takes [m1_] back while the caller holds [m2_]
class RetakeUnderOtherLock {
 public:
  void retake_under_other_bad() {
    std::lock_guard<std::mutex> l1(m1_);
    std::lock_guard<std::mutex> l2(m2_);
    relock_1();
  }

 private:
  void relock_1() {
    m1_.unlock();
    work();
    m1_.lock();
  }

  std::mutex m1_;
  std::mutex m2_;
};

// FN: the helper holds [m1_] again when it takes [m2_], the reverse of the other method's order,
// but once a procedure takes a lock back, any other acquisition may be a hold of its own of the
// same mutex, so the procedure keeps the old accounting: its summary acquires [m1_], and the pair
// with [m2_] is then dropped as unbalanced
class OrderAfterRetake {
 public:
  void FN_retake_then_take_bad() {
    std::lock_guard<std::mutex> l1(m1_);
    retake_then_take_2();
  }

  void FN_reverse_order_bad() {
    std::lock_guard<std::mutex> l2(m2_);
    std::lock_guard<std::mutex> l1(m1_);
  }

 private:
  void retake_then_take_2() {
    m1_.unlock();
    work();
    m1_.lock();
    std::lock_guard<std::mutex> l2(m2_);
  }

  std::mutex m1_;
  std::mutex m2_;
};

// FP: a pointer kept in memory may be rebound between the unlock and the lock, as above, so a lock
// reached through one is never taken to be given back
class RelockThroughPointer {
 public:
  void FP_holder_ok(bool skip) {
    if (skip) {
      return;
    }
    std::lock_guard<std::mutex> l(*m_);
    relock();
  }

 private:
  void relock() {
    m_->unlock();
    work();
    m_->lock();
  }

  std::mutex* m_;
};

// FP: the callee may give the lock up only on some executions, as when it catches an exception
// thrown before its unlock, and its summary cannot tell, so a release made by a callee is never
// taken to be given back by a later acquisition
class TakeAfterCalleeRelease {
 public:
  void FP_callee_release_then_take_ok(bool skip) {
    if (skip) {
      return;
    }
    std::lock_guard<std::mutex> l(m_);
    retake();
  }

 private:
  void release() { m_.unlock(); }

  void retake() {
    release();
    m_.lock();
  }

  std::mutex m_;
};

// FP: for the same reason, the release made by second() before its lock does not give back the
// hold first() took back, so the caller's hold looks held when second() takes the lock
class RelockingChain {
 public:
  void FP_holder_ok(bool skip) {
    if (skip) {
      return;
    }
    std::lock_guard<std::mutex> l(m_);
    first();
  }

 private:
  void second() {
    m_.unlock();
    work();
    m_.lock();
  }

  void first() {
    m_.unlock();
    work();
    m_.lock();
    second();
  }

  std::mutex m_;
};

// FP: the same two levels down from a guard
class HolderThenSend {
 public:
  int FP_holder_then_send_ok(bool skip) {
    if (skip) {
      return -1;
    }
    std::lock_guard<std::mutex> l(m_);
    return send(1);
  }

 private:
  int send_buffer() {
    m_.unlock();
    work();
    m_.lock();
    return 0;
  }

  int send(int type) {
    if (type == 0) {
      return -1;
    }
    m_.unlock();
    void* b = alloc();
    m_.lock();
    if (b == nullptr) {
      return type;
    }
    return send_buffer();
  }

  std::mutex m_;
};

} // namespace retake_released_lock
