/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// every including unit defines INTERNAL_LINKAGE_COUNTER first: a variable of an anonymous
// namespace, even an inline one, is a different object in each translation unit, also when a
// header declares it
#if __cplusplus >= 201703L
namespace internal_linkage {
namespace {
inline constexpr int kCounter = INTERNAL_LINKAGE_COUNTER;
}
} // namespace internal_linkage
#endif
