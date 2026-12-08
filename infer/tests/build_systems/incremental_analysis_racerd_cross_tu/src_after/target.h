/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

#include <mutex>

class Target {
 public:
  void write(int value);

 protected:
  int helper_bad();

 private:
  std::mutex mu_;
  int value_ = 0;
  friend int read_bad(Target&);
};
