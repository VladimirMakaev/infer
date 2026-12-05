/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Included twice by empty_user_ctor.cpp, inside its namespace.

#ifndef EMPTY_USER_CTOR_TWICE_H
#define EMPTY_USER_CTOR_TWICE_H

struct TwiceIncludedGuard {
  explicit TwiceIncludedGuard(Owner&) {}
};

#endif

// A declaration outside the include guard makes Clang read the header again when it is included
// again, so that the guarded part is skipped.
struct TwiceIncludedGuard;
