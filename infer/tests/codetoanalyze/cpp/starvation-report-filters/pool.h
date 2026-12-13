/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

#include <mutex>

// Public methods that perform whole deadlocks. They are defined in pool.cpp and
// ledger.cpp, which are analyzed but whose reports this test filters out (see
// the Makefile), so their callers in users.cpp report the deadlocks.
namespace report_filters {

// a self deadlock performed by private helpers
class Pool {
 public:
  void restart();

 private:
  void stop_locked();
  void drain();
  std::mutex m_;
  bool running_;
};

// a self deadlock whose held lock flush() takes itself
class Flusher {
 public:
  void flush();
  void write_back();

 private:
  std::mutex m_;
  int pending_;
};

// an inversion between private helpers
class Gate {
 public:
  void ab();
  void ba();

 private:
  void ab_locked();
  void ba_locked();
  std::mutex a_;
  std::mutex b_;
};

// a self deadlock performed by private helpers, defined in ledger.cpp
class Ledger {
 public:
  void settle();

 private:
  void close_locked();
  void post();
  std::mutex m_;
};

} // namespace report_filters
