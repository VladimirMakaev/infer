/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#ifndef EMPTY_USER_CTOR_INTERNAL_H
#define EMPTY_USER_CTOR_INTERNAL_H

// Each including file declares InternalPayload.
namespace {
struct InternalValue {
  InternalPayload payload;
  InternalValue() {}
};
} // namespace

#endif // EMPTY_USER_CTOR_INTERNAL_H
