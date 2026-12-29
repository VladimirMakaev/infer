/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <chrono>
#include <condition_variable>
#include <mutex>
#include <shared_mutex>
#include <thread>

using namespace std::chrono_literals;

namespace condition_variable_rechecks {

int value = 42;
int* result;
int count;

void wait_for_local_or_gate(std::mutex& mutex,
                            std::condition_variable& cv,
                            int gate) {
  std::unique_lock<std::mutex> lock(mutex);
  int local = 0;
  cv.wait(lock, [&local, gate] {
    if (local != 0 || gate > 42) {
      return true;
    }
    result = nullptr;
    return false;
  });
}

// FP (latent): no other thread can write `local`, so the wait never returns
// once the predicate is false, but the model havocs `local` after waiting
int FP_call_wait_for_local_or_gate_ok(std::mutex& mutex,
                                      std::condition_variable& cv,
                                      int gate) {
  result = &value;
  wait_for_local_or_gate(mutex, cv, gate);
  return *result;
}

// two wake-ups before the deadline allow the third evaluation
int late_wake_restores_null_bad(std::mutex& mutex,
                                std::condition_variable& cv) {
  std::unique_lock<std::mutex> lock(mutex);
  count = 0;
  result = &value;
  if (cv.wait_for(lock, 1s, [] {
        ++count;
        result = count == 2 ? &value : nullptr;
        return count >= 3;
      })) {
    return *result;
  }
  return 0;
}

// every evaluation that returns true leaves a valid pointer
int late_wake_restores_value_ok(std::mutex& mutex,
                                std::condition_variable& cv) {
  std::unique_lock<std::mutex> lock(mutex);
  count = 0;
  result = &value;
  if (cv.wait_for(lock, 1s, [] {
        ++count;
        result = count == 2 ? nullptr : &value;
        return count >= 3;
      })) {
    return *result;
  }
  return 0;
}

bool unlocked;

struct ObservableMutex {
  std::mutex mutex;
  void lock() { mutex.lock(); }
  void unlock() {
    unlocked = true;
    mutex.unlock();
  }
};

using WrappedLock = std::unique_lock<ObservableMutex>;

// the wait unlocks the mutex before it evaluates the predicate again
int custom_mutex_wrapped_by_unique_lock_ok(std::condition_variable_any& cv) {
  ObservableMutex mutex;
  WrappedLock lock(mutex);
  unlocked = false;
  count = 0;
  result = &value;
  cv.wait_for(lock, 1ms, [] {
    if (++count > 1 && !unlocked) {
      result = nullptr;
    }
    return false;
  });
  return *result;
}

struct ObservableSharedMutex {
  std::shared_mutex mutex;
  void lock_shared() { mutex.lock_shared(); }
  void unlock_shared() {
    unlocked = true;
    mutex.unlock_shared();
  }
};

int custom_mutex_wrapped_by_shared_lock_ok(std::condition_variable_any& cv) {
  ObservableSharedMutex mutex;
  std::shared_lock<ObservableSharedMutex> lock(mutex);
  unlocked = false;
  count = 0;
  result = &value;
  cv.wait_for(lock, 1ms, [] {
    if (++count > 1 && !unlocked) {
      result = nullptr;
    }
    return false;
  });
  return *result;
}

struct DerivedLock : std::unique_lock<std::mutex> {
  using std::unique_lock<std::mutex>::unique_lock;
  void unlock() {
    unlocked = true;
    std::unique_lock<std::mutex>::unlock();
  }
};

int derived_lock_ok(std::condition_variable_any& cv) {
  std::mutex mutex;
  DerivedLock lock(mutex);
  unlocked = false;
  count = 0;
  result = &value;
  cv.wait_for(lock, 1ms, [] {
    if (++count > 1 && !unlocked) {
      result = nullptr;
    }
    return false;
  });
  return *result;
}

std::mutex permit_mutex;
std::condition_variable permit_cv;
bool permitted;
struct NotPermitted {};

// a writer can set `permitted` before the predicate is evaluated again
int writer_can_prevent_throw_bad() {
  std::unique_lock<std::mutex> lock(permit_mutex);
  permitted = false;
  count = 0;
  result = &value;
  std::thread writer([] {
    std::lock_guard<std::mutex> guard(permit_mutex);
    permitted = true;
    permit_cv.notify_one();
  });
  bool ready = false;
  try {
    ready = permit_cv.wait_for(lock, 1s, [] {
      if (++count == 1) {
        result = nullptr;
        return false;
      }
      if (!permitted) {
        throw NotPermitted{};
      }
      return true;
    });
  } catch (const NotPermitted&) {
  }
  lock.unlock();
  writer.join();
  if (ready) {
    return *result;
  }
  return 0;
}

void wait_for_formal_gate(std::mutex& mutex,
                          std::condition_variable& cv,
                          int gate) {
  std::unique_lock<std::mutex> lock(mutex);
  cv.wait(lock, [&gate] {
    if (gate > 42) {
      return true;
    }
    result = nullptr;
    return false;
  });
}

// FP (latent): `gate` is this call's own copy, so no other thread can write
// it and the wait never returns once the predicate is false
int FP_call_wait_for_formal_gate_ok(std::mutex& mutex,
                                    std::condition_variable& cv,
                                    int gate) {
  result = &value;
  wait_for_formal_gate(mutex, cv, gate);
  return *result;
}

// FP (latent): same, read in the waiting procedure itself
int FP_wait_for_formal_gate_then_read_ok(std::mutex& mutex,
                                         std::condition_variable& cv,
                                         int gate) {
  result = &value;
  std::unique_lock<std::mutex> lock(mutex);
  cv.wait(lock, [&gate] {
    if (gate > 42) {
      return true;
    }
    result = nullptr;
    return false;
  });
  return *result;
}

void wait_for_formal_gate_by_value(std::mutex& mutex,
                                   std::condition_variable& cv,
                                   int gate) {
  std::unique_lock<std::mutex> lock(mutex);
  cv.wait(lock, [gate] {
    if (gate > 42) {
      return true;
    }
    result = nullptr;
    return false;
  });
}

// FP (latent): captured by value, nothing to havoc
int FP_call_wait_for_formal_gate_by_value_ok(std::mutex& mutex,
                                             std::condition_variable& cv,
                                             int gate) {
  result = &value;
  wait_for_formal_gate_by_value(mutex, cv, gate);
  return *result;
}

struct Slot {
  std::mutex mutex;
  std::condition_variable cv;
  bool ready;
};

void wait_for_slot(Slot* slot, int index) {
  std::unique_lock<std::mutex> lock(slot->mutex);
  slot->cv.wait(lock, [&] {
    if (index < 0) {
      result = nullptr;
      return false;
    }
    return slot->ready;
  });
}

// FP (latent): `slot` is shared but `index` is this call's own copy, and an
// invalid index makes the predicate false forever
int FP_call_wait_for_slot_ok(Slot* slot, int index) {
  result = &value;
  wait_for_slot(slot, index);
  return *result;
}

} // namespace condition_variable_rechecks
