/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// The constructor and the destructor are defined in another file.
class Counter {
 public:
  Counter(int start);
  ~Counter();
  void incr() { n_++; }

 private:
  int n_;
};
