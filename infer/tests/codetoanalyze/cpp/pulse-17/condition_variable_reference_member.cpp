/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// While the lock is released, the model of `cv.wait(lock, pred)` forgets what other threads may
// change through the predicate's `this`. A reference member cannot be re-seated: after the wait it
// refers to the same object, whose scalar and pointer fields are forgotten like those of `this`,
// and so are those of its member objects. A pointer member can be re-seated, so its target is
// forgotten too, and so is the target of a reference to const, which cannot be written through.

#include <chrono>
#include <condition_variable>
#include <mutex>
#include <queue>

namespace condition_variable_reference_member {

struct Item {
  int* ptr;
};

struct Cursor {
  int* position;
};

struct Source {
  std::queue<int*> inputs_;
  int* current_ = nullptr;
  Cursor cursor_;

  Item take() {
    if (inputs_.empty()) {
      return Item{nullptr};
    }
    Item item{inputs_.front()};
    inputs_.pop();
    return item;
  }

  int* current() const {
    if (current_ == nullptr) {
      return nullptr;
    }
    return current_;
  }

  int* position() const {
    if (cursor_.position == nullptr) {
      return nullptr;
    }
    return cursor_.position;
  }

  Item take_never_null() {
    static int fallback;
    if (inputs_.empty()) {
      return Item{&fallback};
    }
    Item item{inputs_.front()};
    inputs_.pop();
    return item;
  }
};

struct ReferenceMember {
  Source& src_;
  std::mutex lock_;
  std::condition_variable cv_;
  int count_ = 0;

  void await_input() {
    std::unique_lock<std::mutex> lk(lock_);
    cv_.wait(lk, [this] { return count_ != 0; });
  }

  // the queue of the source was not read before the wait, so whether take()
  // returns null still depends on the caller's source
  int take_after_predicate_wait_latent() {
    std::unique_lock<std::mutex> lk(lock_);
    cv_.wait(lk, [this] { return count_ != 0; });
    count_--;
    Item item = src_.take();
    lk.unlock();
    return *item.ptr;
  }

  void same_source_after_predicate_wait_ok() {
    Source* before = &src_;
    std::unique_lock<std::mutex> lk(lock_);
    cv_.wait(lk, [this] { return count_ != 0; });
    if (&src_ != before) {
      int* p = nullptr;
      *p = 42;
    }
  }

  // the wait returns once another thread has set the current input
  int current_nonnull_predicate_ok() {
    std::unique_lock<std::mutex> lk(lock_);
    src_.current_ = nullptr;
    cv_.wait(lk, [this] { return src_.current_ != nullptr; });
    return *src_.current_;
  }

  // another thread may clear the current input while the lock is released
  int current_after_wait_for_bad() {
    std::unique_lock<std::mutex> lk(lock_);
    if (!cv_.wait_for(
            lk, std::chrono::seconds(1), [this] { return count_ != 0; })) {
      return -1;
    }
    return *src_.current();
  }

  int take_never_null_after_predicate_wait_ok() {
    std::unique_lock<std::mutex> lk(lock_);
    cv_.wait(lk, [this] { return count_ != 0; });
    count_--;
    Item item = src_.take_never_null();
    lk.unlock();
    return *item.ptr;
  }
};

struct EmbeddedMember {
  Source src_;
  std::mutex lock_;
  std::condition_variable cv_;
  int count_ = 0;

  int take_after_predicate_wait_latent() {
    std::unique_lock<std::mutex> lk(lock_);
    cv_.wait(lk, [this] { return count_ != 0; });
    count_--;
    Item item = src_.take();
    lk.unlock();
    return *item.ptr;
  }
};

// A pointer member can be re-seated by another thread while the lock is released, so the
// report after the wait stays.
struct PointerMember {
  Source* src_;
  std::mutex lock_;
  std::condition_variable cv_;
  int count_ = 0;

  int take_after_predicate_wait_bad() {
    std::unique_lock<std::mutex> lk(lock_);
    cv_.wait(lk, [this] { return count_ != 0; });
    count_--;
    Item item = src_->take();
    lk.unlock();
    return *item.ptr;
  }
};

struct PointerReferenceMember {
  int*& slot_;
  std::mutex lock_;
  std::condition_variable cv_;
  bool ready_ = false;

  void await_ready() {
    std::unique_lock<std::mutex> lk(lock_);
    cv_.wait(lk, [this] { return ready_; });
  }
};

int* checked(int* p) {
  if (p == nullptr) {
    return nullptr;
  }
  return p;
}

// another thread may clear the cursor of the source during the wait
int position_after_callee_wait_bad(ReferenceMember& consumer) {
  static int live = 42;
  consumer.src_.cursor_.position = &live;
  consumer.count_ = 0;
  consumer.await_input();
  return *consumer.src_.position();
}

// Known false negative, the other side of take_after_predicate_wait_latent:
// another thread may drain the queue of the source during the wait, but the
// wait does not forget what is in a queue, so take() is assumed to find the
// input queued before
int FN_queued_input_drained_during_wait_bad(ReferenceMember& consumer) {
  static int input = 42;
  consumer.src_.inputs_.push(&input);
  consumer.count_ = 0;
  return consumer.take_after_predicate_wait_latent();
}

struct ConstReferenceMember {
  int* const& slot_;
  std::mutex lock_;
  std::condition_variable cv_;
  bool ready_ = false;

  void await_ready() {
    std::unique_lock<std::mutex> lk(lock_);
    cv_.wait(lk, [this] { return ready_; });
  }
};

// the pointer is const: no thread can clear it during the wait
int const_slot_after_callee_wait_ok() {
  static int live = 42;
  int* const slot = &live;
  ConstReferenceMember consumer{slot};
  consumer.ready_ = false;
  consumer.await_ready();
  return *checked(slot);
}

// Known false negative: another thread may clear the pointer during the wait,
// but the consumer only holds a reference to const, which the wait treats as a
// pointer member, without writing what it refers to
int FN_slot_behind_const_reference_bad(int*& slot) {
  static int live = 42;
  slot = &live;
  ConstReferenceMember consumer{slot};
  consumer.ready_ = false;
  consumer.await_ready();
  return *checked(slot);
}

// another thread may clear the pointer that [slot_] refers to during the wait
int slot_after_callee_wait_bad(PointerReferenceMember& consumer) {
  static int live = 42;
  consumer.slot_ = &live;
  consumer.ready_ = false;
  consumer.await_ready();
  return *checked(consumer.slot_);
}

// the count says that an input is pending, but the source is empty
int notify_without_input_bad() {
  Source src;
  ReferenceMember consumer{src};
  consumer.count_ = 1;
  return consumer.take_after_predicate_wait_latent();
}

int take_from_fresh_source_bad() {
  Source src;
  Item item = src.take();
  return *item.ptr;
}

int take_never_null_from_fresh_source_ok() {
  Source src;
  Item item = src.take_never_null();
  return *item.ptr;
}

} // namespace condition_variable_reference_member
