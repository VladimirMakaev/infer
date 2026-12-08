/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <condition_variable>
#include <memory>
#include <mutex>
#include <new>
#include <string>

namespace condition_variable_wait_writes {

// While `cv.wait(lock, pred)` has released the lock, other threads may change
// what `pred` can reach, so the wait gives that state fresh values. Those are
// not writes by the waiting procedure.

struct Channel {
  std::mutex m;
  std::condition_variable cv;
  bool ready = false;
  int value = 0;

  int await_value() {
    std::unique_lock<std::mutex> lock(m);
    cv.wait(lock, [this] { return ready; });
    return value;
  }

  int await_then_consume() {
    std::unique_lock<std::mutex> lock(m);
    cv.wait(lock, [this] { return ready; });
    ready = false;
    return value;
  }

  int reset_then_await() {
    std::unique_lock<std::mutex> lock(m);
    ready = false;
    cv.wait(lock, [this] { return ready; });
    return value;
  }

  int await_value_with(std::unique_lock<std::mutex>& lock) {
    cv.wait(lock, [this] { return ready; });
    return value;
  }
};

// the parameter is only used to reach the object that waits; the wait releases
// only the lock that `await_value` took itself, so no caller can hold it, and
// whatever keeps the caller's owner alive still does during the wait
int await_through_shared_ptr_bad(std::shared_ptr<Channel> channel) {
  return channel->await_value();
}

int await_through_raw_pointer_bad(std::shared_ptr<Channel> channel) {
  Channel* c = channel.get();
  std::unique_lock<std::mutex> lock(c->m);
  c->cv.wait(lock, [c] { return c->ready; });
  return c->value;
}

// the procedure itself writes the pointee after the wait
int await_then_consume_ok(std::shared_ptr<Channel> channel) {
  return channel->await_then_consume();
}

// the procedure itself writes what the predicate reads before the wait
int reset_then_await_ok(std::shared_ptr<Channel> channel) {
  return channel->reset_then_await();
}

struct Job {
  int value = 42;

  // the caller locked `m` before the call
  int wait_ready(std::mutex& m, std::condition_variable& cv, bool& ready) {
    std::unique_lock<std::mutex> lock(m, std::adopt_lock);
    cv.wait(lock, [this, &ready] { return ready && value != 0; });
    return value;
  }
};

// The wait releases a lock that the caller holds. Another thread can then
// release the caller's owner of the job, and only the parameter keeps it alive
// until the wait returns.
int wait_owns_job_ok(std::shared_ptr<Job> job,
                     std::mutex& m,
                     std::condition_variable& cv,
                     bool& ready) {
  return job->wait_ready(m, cv, ready);
}

// same, with the caller's lock object
int wait_with_callers_lock_ok(std::shared_ptr<Channel> channel,
                              std::unique_lock<std::mutex>& lock) {
  return channel->await_value_with(lock);
}

struct Handoff {
  bool ready = false;
  int value = 42;

  // the lock first holds `own`, then is given a lock on `callers`, which the
  // caller holds
  int wait_reassigned(std::mutex& own,
                      std::mutex& callers,
                      std::condition_variable& cv) {
    std::unique_lock<std::mutex> lock(own);
    lock.unlock();
    lock = std::unique_lock<std::mutex>(callers, std::adopt_lock);
    cv.wait(lock, [this] { return ready; });
    return value;
  }

  // the lock on `own` is swapped with the caller's lock object
  int wait_swapped(std::mutex& own,
                   std::unique_lock<std::mutex>& callers,
                   std::condition_variable& cv) {
    std::unique_lock<std::mutex> mine(own);
    mine.swap(callers);
    cv.wait(mine, [this] { return ready; });
    int v = value;
    mine.swap(callers);
    return v;
  }

  // the lock that locked `own` is moved, and still holds `own`
  int wait_moved(std::mutex& own, std::condition_variable& cv) {
    std::unique_lock<std::mutex> first(own);
    std::unique_lock<std::mutex> lock(std::move(first));
    cv.wait(lock, [this] { return ready; });
    return value;
  }
};

// after a move assignment or a swap, the wait releases a lock that the caller
// holds, as in wait_owns_job_ok
int wait_reassigned_lock_ok(std::shared_ptr<Handoff> handoff,
                            std::mutex& own,
                            std::mutex& callers,
                            std::condition_variable& cv) {
  return handoff->wait_reassigned(own, callers, cv);
}

int wait_swapped_lock_ok(std::shared_ptr<Handoff> handoff,
                         std::mutex& own,
                         std::unique_lock<std::mutex>& callers,
                         std::condition_variable& cv) {
  return handoff->wait_swapped(own, callers, cv);
}

// a moved lock still holds the mutex that the procedure locked itself, as in
// await_through_shared_ptr_bad
int wait_moved_lock_bad(std::shared_ptr<Handoff> handoff,
                        std::mutex& own,
                        std::condition_variable& cv) {
  return handoff->wait_moved(own, cv);
}

struct Rebuilt {
  bool ready = false;
  int value = 42;

  // storage that held a lock on `own` is reused, in place, by a lock adopting
  // `callers`, which the caller holds
  int wait_reconstructed(std::mutex& own,
                         std::mutex& callers,
                         std::condition_variable& cv) {
    alignas(std::unique_lock<std::mutex>) unsigned char
        buf[sizeof(std::unique_lock<std::mutex>)];
    std::unique_lock<std::mutex>* l =
        new (buf) std::unique_lock<std::mutex>(own);
    l->~unique_lock();
    l = new (buf) std::unique_lock<std::mutex>(callers, std::adopt_lock);
    cv.wait(*l, [this] { return ready; });
    int v = value;
    l->release();
    return v;
  }

  union Slot {
    Slot() {}
    ~Slot() {}
    std::unique_lock<std::mutex> lk;
  };

  // same, through a union member
  int wait_union(std::mutex& own,
                 std::mutex& callers,
                 std::condition_variable& cv) {
    Slot s;
    new (&s.lk) std::unique_lock<std::mutex>(own);
    s.lk.~unique_lock();
    new (&s.lk) std::unique_lock<std::mutex>(callers, std::adopt_lock);
    cv.wait(s.lk, [this] { return ready; });
    int v = value;
    s.lk.release();
    return v;
  }

  // same, reusing the storage without destroying the unlocked lock first
  int wait_reused(std::mutex& own,
                  std::mutex& callers,
                  std::condition_variable& cv) {
    alignas(std::unique_lock<std::mutex>) unsigned char
        buf[sizeof(std::unique_lock<std::mutex>)];
    std::unique_lock<std::mutex>* l =
        new (buf) std::unique_lock<std::mutex>(own);
    l->unlock();
    l = new (buf) std::unique_lock<std::mutex>(callers, std::adopt_lock);
    cv.wait(*l, [this] { return ready; });
    int v = value;
    l->release();
    return v;
  }
};

// the wait releases a lock that the caller holds, built where a lock on `own`
// was before
int wait_reconstructed_ok(std::shared_ptr<Rebuilt> rebuilt,
                          std::mutex& own,
                          std::mutex& callers,
                          std::condition_variable& cv) {
  return rebuilt->wait_reconstructed(own, callers, cv);
}

int wait_union_ok(std::shared_ptr<Rebuilt> rebuilt,
                  std::mutex& own,
                  std::mutex& callers,
                  std::condition_variable& cv) {
  return rebuilt->wait_union(own, callers, cv);
}

int wait_reused_ok(std::shared_ptr<Rebuilt> rebuilt,
                   std::mutex& own,
                   std::mutex& callers,
                   std::condition_variable& cv) {
  return rebuilt->wait_reused(own, callers, cv);
}

void wait_for_flag(std::mutex& m, std::condition_variable& cv, bool* flag) {
  std::unique_lock<std::mutex> lock(m);
  cv.wait(lock, [flag] { return *flag; });
}

// callers still see the value that another thread stored during the wait
int call_wait_for_flag_ok(std::mutex& m, std::condition_variable& cv) {
  bool flag = false;
  wait_for_flag(m, cv, &flag);
  if (!flag) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

void wait_then_clear_flag(std::mutex& m,
                          std::condition_variable& cv,
                          bool* flag) {
  std::unique_lock<std::mutex> lock(m);
  cv.wait(lock, [flag] { return *flag; });
  *flag = false;
}

// the write that the waiting procedure does after the wait reaches callers
int call_wait_then_clear_flag_bad(std::mutex& m, std::condition_variable& cv) {
  bool flag = false;
  wait_then_clear_flag(m, cv, &flag);
  if (!flag) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct Message {
  bool ready;
  std::string text;
};

void consume(const Message& msg);

// the copy keeps the message from before the wait, which other threads may
// change
void copy_before_wait_ok(std::mutex& m,
                         std::condition_variable& cv,
                         Message* msg) {
  std::unique_lock<std::mutex> lock(m);
  Message before = *msg;
  cv.wait(lock, [msg] { return msg->ready; });
  consume(before);
}

void copy_without_wait_bad(Message* msg) {
  Message before = *msg;
  consume(before);
}

struct Extra {
  int x;
};

// More fields than the abstract state keeps edges for: the wait must replace
// only the edge that it havocs, or the alias to `slot` is lost and so is the
// null dereference.
struct ManyFields {
  int pad_0;
  int pad_1;
  int pad_2;
  int pad_3;
  int pad_4;
  int pad_5;
  int pad_6;
  int pad_7;
  int pad_8;
  int pad_9;
  int pad_10;
  int pad_11;
  int pad_12;
  int pad_13;
  int pad_14;
  int pad_15;
  int pad_16;
  int pad_17;
  int pad_18;
  int pad_19;
  int pad_20;
  int pad_21;
  int pad_22;
  int pad_23;
  int pad_24;
  int pad_25;
  int pad_26;
  int pad_27;
  int pad_28;
  int pad_29;
  int pad_30;
  int pad_31;
  int pad_32;
  int pad_33;
  int pad_34;
  int pad_35;
  int pad_36;
  int pad_37;
  int pad_38;
  int pad_39;
  int pad_40;
  int pad_41;
  int pad_42;
  int pad_43;
  int pad_44;
  int pad_45;
  int pad_46;
  int pad_47;
  int pad_48;
  int pad_49;
  int pad_50;
  int pad_51;
  int pad_52;
  int pad_53;
  int pad_54;
  int pad_55;
  int pad_56;
  int* slot;
  bool ready;
  Extra extra_0, extra_1, extra_2, extra_3, extra_4, extra_5, extra_6;

  int null_through_alias_after_wait_bad(std::mutex& m,
                                        std::condition_variable& cv) {
    std::unique_lock<std::mutex> lock(m);
    int sum = pad_0 + pad_1 + pad_2 + pad_3 + pad_4 + pad_5 + pad_6 + pad_7 +
              pad_8 + pad_9 + pad_10 + pad_11 + pad_12 + pad_13 + pad_14 +
              pad_15 + pad_16 + pad_17 + pad_18 + pad_19 + pad_20 + pad_21 +
              pad_22 + pad_23 + pad_24 + pad_25 + pad_26 + pad_27 + pad_28 +
              pad_29 + pad_30 + pad_31 + pad_32 + pad_33;
    int** alias = &slot;
    ready = false;
    cv.wait(lock, [this] { return ready; });
    extra_0.x = 0;
    extra_1.x = 0;
    extra_2.x = 0;
    extra_3.x = 0;
    extra_4.x = 0;
    extra_5.x = 0;
    extra_6.x = 0;
    *alias = nullptr;
    return sum + *slot;
  }
};

} // namespace condition_variable_wait_writes
