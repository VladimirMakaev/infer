/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// See dedup_frames.h. Callers in another file of the public methods there: each
// inherits a whole deadlock from a method that reports it in dedup_frames.cpp,
// so none of them may repeat it here.

#include "dedup_frames.h"

namespace dedup_frames {

class App {
 public:
  // Link::state_bad() reports the inversion: its helper ensure() cannot
  int poll_ok() { return link_->state_bad(); }
  void toggle_ok() { link_->enable_bad(); }
  // Pool::restart_bad() reports the self deadlock: stop_locked() cannot
  void reset_ok() { pool_->restart_bad(); }

 private:
  Link* link_;
  Pool* pool_;
};

// The arguments make the self deadlock: forward() takes two accounts' locks,
// and passing one account twice makes them one. forward() sees two locks and
// reports no self deadlock, so this caller reports it.
void self_forward_bad(Account* account) { account->forward(*account); }

// destroying the member runs Pool's destructor, which reports for itself
class Holder {
 public:
  ~Holder() {}

 private:
  Pool pool_;
};

// The control: a different pair taken in this file is still reported here.
class OwnPair {
 public:
  void first_then_second_bad() {
    std::lock_guard<std::mutex> f(first_);
    std::lock_guard<std::mutex> s(second_);
  }
  void second_then_first_bad() {
    std::lock_guard<std::mutex> s(second_);
    std::lock_guard<std::mutex> f(first_);
  }

 private:
  std::mutex first_;
  std::mutex second_;
};

void drive(App* app, OwnPair* own) {
  app->poll_ok();
  app->toggle_ok();
  app->reset_ok();
  own->first_then_second_bad();
  own->second_then_first_bad();
}

} // namespace dedup_frames
