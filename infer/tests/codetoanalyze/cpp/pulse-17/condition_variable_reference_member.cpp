/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// While the lock is released, the model of `cv.wait(lock, pred)` gives what the
// predicate's `this` points to an unknown effect, as an unknown call that takes
// `this` would. Whether the getter returns null after the wait then depends on
// the queue of the caller, so the reference-member and embedded-member rows are
// latent. The never-null controls must stay silent and the fresh-source row
// must stay manifest.

#include <condition_variable>
#include <mutex>
#include <queue>

namespace condition_variable_reference_member {

struct Item {
  int* ptr;
};

struct Source {
  std::queue<int*> inputs_;

  Item take() {
    if (inputs_.empty()) {
      return Item{nullptr};
    }
    Item item{inputs_.front()};
    inputs_.pop();
    return item;
  }

  Item take_never_null() {
    static int fallback;
    if (inputs_.empty()) {
      return Item{&fallback};
    }
    Item item{inputs_.front()};
    inputs_.pop();
    if (item.ptr == nullptr) {
      item.ptr = &fallback;
    }
    return item;
  }
};

struct ReferenceMember {
  Source& src_;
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

// Known false negative: [reseat_to_empty_and_wake] re-seats the pointer member
// to an empty source while the lock is released, so the null after the wait
// should not depend on the caller, but the row is latent.
struct PointerMember {
  Source* src_;
  std::mutex lock_;
  std::condition_variable cv_;
  int count_ = 0;

  int FN_take_after_predicate_wait_bad() {
    std::unique_lock<std::mutex> lk(lock_);
    cv_.wait(lk, [this] { return count_ != 0; });
    count_--;
    Item item = src_->take();
    lk.unlock();
    return *item.ptr;
  }

  // run by another thread while [FN_take_after_predicate_wait_bad] waits
  void reseat_to_empty_and_wake() {
    static Source empty;
    std::lock_guard<std::mutex> lk(lock_);
    src_ = &empty;
    count_++;
    cv_.notify_one();
  }
};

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
