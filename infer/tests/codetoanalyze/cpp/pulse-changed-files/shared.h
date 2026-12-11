/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

#include <string>

struct SharedValue {
  std::string data;
  SharedValue() = default;
  SharedValue(const SharedValue&) = default;
  SharedValue(SharedValue&& other); // defined, copying, in move_operation.cpp
};

struct SharedHolder {
  SharedValue member;
  const SharedValue& get() const { return member; }
};

// the copy site of the changed file, whose analysis consults the move
// constructor of SharedValue
inline void copy_from_shared_header_bad(const SharedHolder& h) {
  auto x = h.get();
}
