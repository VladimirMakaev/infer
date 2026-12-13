/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

#include <mutex>

// Public methods that perform whole deadlocks, defined in pool.cpp. That file
// is not among the changed files of this test (see changed_files.txt): the run
// computes the summaries of its procedures for users.cpp, and reports nothing
// in it.
namespace changed_files {

class Pool {
 public:
  // a self deadlock performed by private helpers
  void restart();
  // a self deadlock whose held lock flush() takes itself, on a lock of its own
  void flush();

 private:
  void stop_locked();
  void drain();
  void write_back();
  std::mutex m_;
  std::mutex flush_m_;
};

// an inversion: ensure() takes rereg_ then al_, enable() holds al_ into it
class Link {
 public:
  int state();
  void enable();

 private:
  void ensure();
  std::recursive_mutex al_;
  std::mutex rereg_;
  bool connected_;
  int state_;
};

} // namespace changed_files
