/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Known false positive. While the lock is released, the model of `cv.wait(lock, pred)` forgets
// what other threads may change through the predicate's `this`, and it also replaces the binding of
// each pointer or reference member of `this` with a fresh target. A reference cannot be re-seated,
// so after the wait the referenced object should be the one from the precondition, with only its
// contents forgotten, as for an embedded member. With the binding replaced, the empty-queue branch
// of the getter is conditioned on values that no caller can reach, so the null it returns is
// reported as a manifest null dereference. Once reference-member bindings are kept like the
// binding of `this`, the FP_ row becomes latent, as the embedded-member row is today; the
// never-null controls must stay silent, and the pointer-member and fresh-source rows must stay
// manifest.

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
    return item;
  }
};

struct ReferenceMember {
  Source& src_;
  std::mutex lock_;
  std::condition_variable cv_;
  int count_ = 0;

  int FP_take_after_predicate_wait_latent() {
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
