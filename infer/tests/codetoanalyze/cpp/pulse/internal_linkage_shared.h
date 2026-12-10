/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

#if __cplusplus >= 201703L
namespace internal_linkage {

// an inline variable has external linkage: one object in every translation unit
inline constexpr int kShared = 7;

// so does an instantiation of a variable template that is not static
template <int N>
inline constexpr int twice_v = 2 * N;

} // namespace internal_linkage
#endif
