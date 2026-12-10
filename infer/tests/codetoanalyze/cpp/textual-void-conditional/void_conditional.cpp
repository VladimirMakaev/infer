/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// assert(e) expands to a conditional whose branches are void. Each procedure below asserts, and the
// Textual round trip keeps its body: the round trip reports what the native capture reports.

#include <assert.h>
#include <stdint.h>

struct Executor {
  int value;
};

// A keep-alive that tags the executor pointer with flag bits in one integer and checks its
// arguments with assert. A dummy keep-alive holds no executor.
class TaggedKeepAlive {
 public:
  static constexpr uintptr_t kDummyFlag = 1;
  static constexpr uintptr_t kFlagMask = 3;

  TaggedKeepAlive(Executor* executor, uintptr_t flags)
      : storage_(reinterpret_cast<uintptr_t>(executor) | flags),
        executor_(flags == kDummyFlag ? nullptr : executor) {
    assert(executor);
    assert(!(reinterpret_cast<uintptr_t>(executor) & kFlagMask));
    assert(!(flags & ~kFlagMask));
  }

  Executor* executor() const { return executor_; }

 private:
  uintptr_t storage_;
  Executor* executor_;
};

// the shape of a future's wait(): keep the executor alive and use it
int wait_ok() {
  Executor executor{0};
  TaggedKeepAlive keepAlive{&executor, 0};
  return keepAlive.executor()->value;
}

int dummy_keep_alive_bad() {
  Executor executor{0};
  TaggedKeepAlive keepAlive{&executor, TaggedKeepAlive::kDummyFlag};
  return keepAlive.executor()->value;
}

int deref_after_assert_bad(int* p) {
  int* q = nullptr;
  assert(p);
  return *q;
}

int deref_after_assert_ok(int* p) {
  assert(p);
  return *p;
}
