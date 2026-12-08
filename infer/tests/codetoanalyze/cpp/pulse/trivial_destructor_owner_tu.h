/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#pragma once

// Each translation unit that includes this header gets its own class, under one name. Only one of
// them has a trivial destructor; the body of the other one is not available.
namespace {
struct SharedNameHolder {
  int* target;
#ifdef TRIVIAL_DESTRUCTOR_OWNER_UNKNOWN_DESTRUCTOR
  ~SharedNameHolder();
#else
  ~SharedNameHolder() = default;
#endif
};
} // namespace
