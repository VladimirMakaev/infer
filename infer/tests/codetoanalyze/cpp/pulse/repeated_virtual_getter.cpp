/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Known false positive. Each call of a virtual getter that Pulse cannot resolve
// returns a fresh value, so the caller's test of `node_->sub()` says nothing
// about the second call inside `input()`. The null comes from `input()`'s own
// branch on that fresh value, so the dereference is reported as manifest. A
// consuming method (a `pop()`) has the same shape, and its second call may
// really return null, so the FP_ row stays until Pulse can tell the two apart.

namespace repeated_virtual_getter {

struct Buf {
  int v;
};

struct Sub {
  Buf* buf;
};

struct Node {
  virtual Sub* sub() = 0;
};

struct Sched {
  Node* node_;

  Buf* input() {
    if (Sub* s = node_->sub()) {
      return s->buf;
    }
    return nullptr;
  }

  int FP_guarded_by_same_getter_ok() {
    if (node_->sub()) {
      return input()->v;
    }
    return 0;
  }

  int checked_result_ok() {
    Buf* b = input();
    if (b) {
      return b->v;
    }
    return 0;
  }

  int unguarded_bad() { return input()->v; }
};

} // namespace repeated_virtual_getter
