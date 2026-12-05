/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Constants defined in a header: every translation unit that includes it has its own definition
// and its own initializer. Both multi_tu_constant_use.cpp and multi_tu_constant_other.cpp use them.

template <bool B>
struct MultiTuBool {
  static constexpr bool value = B;
};

struct MultiTuSizes {
  static const int kLength = 4;
};

constexpr int kMultiTuLength = 4;

const int kMultiTuConstLength = 4;
