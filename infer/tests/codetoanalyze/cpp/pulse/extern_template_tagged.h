/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// Tag is local to each including file, and so is Tagged<Tag>, but the
// Tagged<Tag>::get of every file has the same procedure name. The including
// file defines TAG_VALUE first.
namespace explicit_instantiation {

template <class T>
struct Tagged {
  static int get();
};

namespace {
struct Tag {
  enum { value = TAG_VALUE };
};
} // namespace

} // namespace explicit_instantiation
