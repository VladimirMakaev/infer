/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#ifndef EMPTY_USER_CTOR_GUARDED_H
#define EMPTY_USER_CTOR_GUARDED_H

struct GuardedValue {
  float x;
  GuardedValue() {}
};

#endif // EMPTY_USER_CTOR_GUARDED_H
