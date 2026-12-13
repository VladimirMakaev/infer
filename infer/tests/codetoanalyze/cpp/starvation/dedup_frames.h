/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A deadlock is reported by the deepest procedure on the way to it that can
// report: a private helper never does, so the public method above it reports
// for every caller. The classes are defined in dedup_frames.cpp and called from
// dedup_frames_users.cpp, which must not repeat any of their reports.

#pragma once

#include <mutex>

namespace dedup_frames {

// An inversion through a private helper: ensure() takes rereg_ and then al_,
// while enable_bad() holds al_ into ensure().
class Link {
 public:
  int state_bad();
  void enable_bad();

 private:
  void ensure();
  std::recursive_mutex al_;
  std::mutex rereg_;
  bool connected_;
  int state_;
};

// A self deadlock whose held lock is taken in a private helper: stop_locked()
// holds m_ and calls drain(), which takes m_ again.
class Pool {
 public:
  ~Pool();
  void restart_bad();

 private:
  void stop_locked();
  void drain();
  std::mutex m_;
  bool running_;
};

// A self deadlock in a destructor body. The frontend moves the body into an
// inner destructor; the report names the destructor the program calls.
class Closer {
 public:
  ~Closer();
  void flush();

 private:
  std::mutex m_;
  int pending_;
};

// Two locks as forward() sees them: hold_both() takes this account's m_ and
// then other's. Only a caller passing one account twice makes them one lock, so
// forward() has no self deadlock to report for it.
class Account {
 public:
  void forward(Account& other);

 private:
  void hold_both(Account& other);
  std::mutex m_;
};

} // namespace dedup_frames
