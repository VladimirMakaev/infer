/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// An enum local to a function of this header is an enum per translation unit,
// though both print as MultiTuLocal: the two units including the header
// specialize MultiTuWidth on their own enum with their own constant.
template <class T>
struct MultiTuWidth;

static auto multi_tu_make_enum() {
  enum class MultiTuLocal : MULTI_TU_UNDERLYING { tag };
  return MultiTuLocal::tag;
}

using MultiTuLocalEnum = decltype(multi_tu_make_enum());

template <>
struct MultiTuWidth<MultiTuLocalEnum> {
  static constexpr int value = MULTI_TU_WIDTH;
};
