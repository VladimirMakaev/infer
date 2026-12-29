/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <chrono>
#include <condition_variable>
#include <functional>
#include <mutex>
#include <optional>

namespace condition_variable {

struct Job {
  int id;
};

class Worker {
 public:
  int wait_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    job_ = nullptr;
    cv_.wait(lock, [this] { return job_ != nullptr; });
    return job_->id;
  }

  int no_wait_bad() {
    std::unique_lock<std::mutex> lock(mutex_);
    job_ = nullptr;
    return job_->id;
  }

  int wait_for_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    job_ = nullptr;
    if (!cv_.wait_for(lock, std::chrono::seconds(1), [this] {
          return job_ != nullptr;
        })) {
      return -1;
    }
    return job_->id;
  }

  // Pulse cannot apply the summary of a lambda that captures [this], so the
  // wait havocs [*this] instead of returning the value of the predicate
  int FN_wait_for_timeout_bad() {
    std::unique_lock<std::mutex> lock(mutex_);
    job_ = nullptr;
    if (!cv_.wait_for(lock, std::chrono::seconds(1), [this] {
          return job_ != nullptr;
        })) {
      return job_->id;
    }
    return 0;
  }

  int wait_until_ok(std::chrono::steady_clock::time_point deadline) {
    std::unique_lock<std::mutex> lock(mutex_);
    job_ = nullptr;
    if (!cv_.wait_until(lock, deadline, [this] { return job_ != nullptr; })) {
      return -1;
    }
    return job_->id;
  }

  int condition_variable_any_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    job_ = nullptr;
    any_cv_.wait(lock, [this] { return job_ != nullptr; });
    return job_->id;
  }

  int leak_after_wait_bad() {
    std::unique_lock<std::mutex> lock(mutex_);
    job_ = nullptr;
    cv_.wait(lock, [this] { return job_ != nullptr; });
    int* p = new int(job_->id);
    return *p;
  }

  void wait_for_job() {
    std::unique_lock<std::mutex> lock(mutex_);
    cv_.wait(lock, [this] { return job_ != nullptr; });
  }

  void wait_then_clear() {
    std::unique_lock<std::mutex> lock(mutex_);
    cv_.wait(lock, [this] { return job_ != nullptr; });
    job_ = nullptr;
  }

  // the closure stored in [on_job_] refers to the [this] variable, which the
  // wait must not re-bind
  void set_callback_then_wait_then_clear() {
    std::unique_lock<std::mutex> lock(mutex_);
    on_job_ = [this] { job_->id++; };
    cv_.wait(lock, [this] { return job_ != nullptr; });
    job_ = nullptr;
  }

  void submit_then_wait_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    Job* job = new Job{0};
    job_ = job;
    cv_.wait(lock, [this, job] { return job_ != job; });
  }

  std::mutex mutex_;
  std::condition_variable cv_;
  std::condition_variable_any any_cv_;
  std::function<void()> on_job_;
  Job* job_ = nullptr;
};

int call_wait_for_job_ok(Worker& worker) {
  worker.job_ = nullptr;
  worker.wait_for_job();
  return worker.job_->id;
}

int call_wait_then_clear_bad(Worker& worker) {
  worker.wait_then_clear();
  return worker.job_->id;
}

int call_set_callback_then_wait_then_clear_bad(Worker& worker) {
  worker.set_callback_then_wait_then_clear();
  return worker.job_->id;
}

int captured_local_ok(std::mutex& m, std::condition_variable& cv) {
  bool done = false;
  Job* job = nullptr;
  std::unique_lock<std::mutex> lock(m);
  cv.wait(lock, [&] { return done; });
  if (!done) {
    return job->id;
  }
  return 0;
}

int captured_reference_ok(std::mutex& m,
                          std::condition_variable& cv,
                          Job*& job) {
  std::unique_lock<std::mutex> lock(m);
  job = nullptr;
  cv.wait(lock, [&] { return job != nullptr; });
  return job->id;
}

// the wait only havocs what the predicate reads, but other threads can also
// change [job] while the lock is released
int FP_state_not_read_by_predicate_ok(std::mutex& m,
                                      std::condition_variable& cv,
                                      bool& ready,
                                      Job*& job) {
  std::unique_lock<std::mutex> lock(m);
  job = nullptr;
  ready = false;
  cv.wait(lock, [&] { return ready; });
  return job->id;
}

// The generic predicate carries its captured state into the call.
// A successful wait establishes that job is non-null before the
// dereference below.
int generic_lambda_predicate_ok(std::mutex& m,
                                   std::condition_variable& cv,
                                   Job*& job) {
  std::unique_lock<std::mutex> lock(m);
  job = nullptr;
  cv.wait(lock, [&](auto&&...) { return job != nullptr; });
  return job->id;
}

int pointer_captured_by_value_ok(std::mutex& m,
                                 std::condition_variable& cv,
                                 Job** slot) {
  *slot = nullptr;
  std::unique_lock<std::mutex> lock(m);
  cv.wait(lock, [slot] { return *slot != nullptr; });
  return (*slot)->id;
}

void pointer_captured_by_value_leak_bad(std::mutex& m,
                                        std::condition_variable& cv) {
  bool* ready = new bool(false);
  std::unique_lock<std::mutex> lock(m);
  cv.wait(lock, [ready] { return *ready; });
}

struct Holder {
  Job* job;
};

void pointer_owned_by_captured_object_ok(std::mutex& m,
                                         std::condition_variable& cv,
                                         Holder* holder) {
  Job* job = new Job{0};
  holder->job = job;
  std::unique_lock<std::mutex> lock(m);
  cv.wait(lock,
          [holder, job] { return job->id != 0 || holder->job == nullptr; });
}

struct HasJob {
  Job** slot;
  bool operator()() const { return *slot != nullptr; }
};

int function_object_ok(std::mutex& m, std::condition_variable& cv, Job** slot) {
  *slot = nullptr;
  std::unique_lock<std::mutex> lock(m);
  cv.wait(lock, HasJob{slot});
  return (*slot)->id;
}

int std_function_predicate_dereferences_null_bad(std::mutex& m,
                                                 std::condition_variable& cv) {
  Job* job = nullptr;
  std::unique_lock<std::mutex> lock(m);
  std::function<bool()> has_job = [job] { return job->id > 0; };
  cv.wait(lock, has_job);
  return 0;
}

int wait_for_returns_predicate_ok(std::mutex& m, std::condition_variable& cv) {
  bool done = false;
  std::unique_lock<std::mutex> lock(m);
  bool woken = cv.wait_for(lock, std::chrono::seconds(1), [&] { return done; });
  if (woken != done) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int wait_until_captured_local_ok(
    std::mutex& m,
    std::condition_variable_any& cv,
    std::chrono::steady_clock::time_point deadline) {
  Job* job = nullptr;
  std::unique_lock<std::mutex> lock(m);
  if (cv.wait_until(lock, deadline, [&] { return job != nullptr; })) {
    return job->id;
  }
  return 0;
}

int wait_for_timeout_bad(std::mutex& m, std::condition_variable& cv) {
  Job* job = nullptr;
  std::unique_lock<std::mutex> lock(m);
  if (!cv.wait_for(
          lock, std::chrono::seconds(1), [&] { return job != nullptr; })) {
    return job->id;
  }
  return 0;
}

int lock_keeps_mutex_ok(std::mutex& m, std::condition_variable& cv) {
  bool done = false;
  std::unique_lock<std::mutex> lock(m);
  cv.wait(lock, [&] { return done; });
  if (lock.mutex() != &m) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

bool lock_passed_by_value_ok(std::condition_variable& cv,
                             std::unique_lock<std::mutex> lock,
                             bool& done) {
  cv.wait(lock, [&] { return done; });
  return done;
}

int predicate_dereferences_null_bad(std::mutex& m,
                                    std::condition_variable& cv) {
  Job* job = nullptr;
  std::unique_lock<std::mutex> lock(m);
  cv.wait(lock, [job] { return job->id > 0; });
  return 0;
}

int predicate_holds_on_entry_leak_bad(std::mutex& m,
                                      std::condition_variable& cv) {
  int* p = new int(42);
  std::unique_lock<std::mutex> lock(m);
  cv.wait(lock, [&] { return p != nullptr; });
  return *p;
}

bool global_ready;

// as far as Pulse knows the predicate never holds, but the code after the wait
// is still analyzed
int global_predicate_leak_bad(std::mutex& m, std::condition_variable& cv) {
  std::unique_lock<std::mutex> lock(m);
  global_ready = false;
  cv.wait(lock, [] { return global_ready; });
  int* p = new int(42);
  return *p;
}

Job* global_job;

// the wait does not havoc the globals that the predicate reads
int FP_global_predicate_ok(std::mutex& m, std::condition_variable& cv) {
  std::unique_lock<std::mutex> lock(m);
  global_job = nullptr;
  cv.wait(lock, [] { return global_job != nullptr; });
  return global_job->id;
}

class OptionalWorker {
 public:
  int wait_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    result_ = std::nullopt;
    cv_.wait(lock, [this] { return result_.has_value(); });
    return result_.value();
  }

  int no_wait_bad() {
    std::unique_lock<std::mutex> lock(mutex_);
    result_ = std::nullopt;
    return result_.value();
  }

 private:
  std::mutex mutex_;
  std::condition_variable cv_;
  std::optional<int> result_;
};

int captured_optional_reference_ok(std::mutex& m,
                                   std::condition_variable& cv,
                                   std::optional<int>& result) {
  std::unique_lock<std::mutex> lock(m);
  result = std::nullopt;
  cv.wait(lock, [&] { return result.has_value(); });
  return *result;
}

struct Queue {
  std::mutex mutex;
  std::condition_variable cv;
  Job* job = nullptr;
};

void wait_then_clear(Queue* queue) {
  std::unique_lock<std::mutex> lock(queue->mutex);
  queue->cv.wait(lock, [queue] { return queue->job != nullptr; });
  queue->job = nullptr;
}

// the path that waits does not depend on the first evaluation of the predicate
int call_wait_then_clear_pointer_bad(Queue& queue) {
  wait_then_clear(&queue);
  return queue.job->id;
}

void wait_for_job(Queue* queue) {
  std::unique_lock<std::mutex> lock(queue->mutex);
  queue->cv.wait(lock, [queue] { return queue->job != nullptr; });
}

int call_wait_for_job_pointer_ok(Queue& queue) {
  queue.job = nullptr;
  wait_for_job(&queue);
  return queue.job->id;
}

int good_job_id = 17;
int* written_by_predicate;
int evaluations;

// each evaluation of the predicate writes null, whether the wait returns at
// once or not
int wait_keeps_predicate_write_bad(std::mutex& m,
                                   std::condition_variable& cv,
                                   bool ready) {
  std::unique_lock<std::mutex> lock(m);
  written_by_predicate = &good_job_id;
  evaluations = 0;
  cv.wait(lock, [ready] {
    written_by_predicate = nullptr;
    return ++evaluations > 1 || ready;
  });
  return *written_by_predicate;
}

int wait_keeps_predicate_write_ok(std::mutex& m,
                                  std::condition_variable_any& cv,
                                  bool ready) {
  std::unique_lock<std::mutex> lock(m);
  written_by_predicate = nullptr;
  evaluations = 0;
  cv.wait(lock, [ready] {
    written_by_predicate = &good_job_id;
    return ++evaluations > 1 || ready;
  });
  return *written_by_predicate;
}

// FP: on timeout, the wait evaluates the predicate again and returns that
// value, but the model also returns the value of its first evaluation
int FP_wait_for_evaluates_predicate_again_ok(std::mutex& m,
                                             std::condition_variable& cv) {
  std::unique_lock<std::mutex> lock(m);
  evaluations = 0;
  cv.wait_for(lock, std::chrono::seconds(1), [] { return ++evaluations > 1; });
  if (evaluations == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int FP_wait_until_evaluates_predicate_again_ok(
    std::mutex& m,
    std::condition_variable_any& cv,
    std::chrono::steady_clock::time_point deadline) {
  std::unique_lock<std::mutex> lock(m);
  evaluations = 0;
  if (!cv.wait_until(lock, deadline, [] { return ++evaluations > 1; })) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int wait_for_evaluates_predicate_again_bad(std::mutex& m,
                                           std::condition_variable& cv) {
  std::unique_lock<std::mutex> lock(m);
  evaluations = 0;
  cv.wait_for(lock, std::chrono::seconds(1), [] { return ++evaluations > 1; });
  if (evaluations == 2) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

bool wait_for_job_briefly(Queue* queue) {
  std::unique_lock<std::mutex> lock(queue->mutex);
  return queue->cv.wait_for(lock, std::chrono::seconds(1), [queue] {
    return queue->job != nullptr;
  });
}

// on a timeout with no writer, the job is still null
int read_after_timeout_bad(Queue& queue) {
  queue.job = nullptr;
  if (!wait_for_job_briefly(&queue)) {
    return queue.job->id;
  }
  return 0;
}

// after a wake-up, the predicate may hold when it is evaluated the third time
int wait_for_third_evaluation_bad(std::condition_variable& cv,
                                  std::unique_lock<std::mutex>& lock) {
  if (cv.wait_for(lock, std::chrono::seconds(1), [count = 0]() mutable {
        return ++count == 3;
      })) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

bool job_ready;

void set_job_ready(std::mutex& m, std::condition_variable_any& cv) {
  std::lock_guard<std::mutex> guard(m);
  job_ready = true;
  cv.notify_one();
}

// another thread may call set_job_ready before the deadline
int wait_until_set_by_writer_bad(
    std::mutex& m,
    std::condition_variable_any& cv,
    std::chrono::steady_clock::time_point deadline) {
  std::unique_lock<std::mutex> lock(m);
  job_ready = false;
  if (cv.wait_until(lock, deadline, [] { return job_ready; })) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

bool lock_released;

struct ObservableLock {
  std::mutex mutex;
  void lock() { mutex.lock(); }
  void unlock() {
    lock_released = true;
    mutex.unlock();
  }
};

// the wait releases the lock before it evaluates the predicate again
int wait_for_custom_lock_ok(std::condition_variable_any& cv) {
  ObservableLock lock;
  lock.lock();
  written_by_predicate = &good_job_id;
  lock_released = false;
  evaluations = 0;
  cv.wait_for(lock, std::chrono::milliseconds(1), [] {
    if (++evaluations > 1 && !lock_released) {
      written_by_predicate = nullptr;
    }
    return false;
  });
  lock.unlock();
  return *written_by_predicate;
}

class SelfWorker {
 public:
  bool has_job() {
    return [this] { return job_ != nullptr; }();
  }

  void wait_then_clear_self() {
    std::unique_lock<std::mutex> lock(mutex_);
    SelfWorker* self = this;
    cv_.wait(lock, [self] { return self->job_ != nullptr; });
    job_ = nullptr;
  }

  void wait_then_clear_indirect() {
    std::unique_lock<std::mutex> lock(mutex_);
    SelfWorker* self = this;
    cv_.wait(lock, [self] { return self->has_job(); });
    job_ = nullptr;
  }

  int wait_for_job_self_ok() {
    std::unique_lock<std::mutex> lock(mutex_);
    job_ = nullptr;
    SelfWorker* self = this;
    cv_.wait(lock, [self] { return self->job_ != nullptr; });
    return job_->id;
  }

  std::mutex mutex_;
  std::condition_variable cv_;
  Job* job_ = nullptr;
};

int call_wait_then_clear_self_bad(SelfWorker& worker) {
  worker.wait_then_clear_self();
  return worker.job_->id;
}

int call_wait_then_clear_indirect_bad(SelfWorker& worker) {
  worker.wait_then_clear_indirect();
  return worker.job_->id;
}

} // namespace condition_variable
