/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The classes of an anonymous namespace in a header are classes per translation
// unit, and so is a specialization with one of them as argument: the two units
// including this header give MULTI_TU_INTERNAL_INDEX different values, and each
// reads its own constants.
namespace {
struct MultiTuInternal {
  static constexpr int k = MULTI_TU_INTERNAL_INDEX;
};

template <class T>
struct MultiTuInternalTemplate {
  static constexpr int k = MULTI_TU_INTERNAL_INDEX;
};

struct MultiTuInternalArg {
  static constexpr int v = MULTI_TU_INTERNAL_INDEX;
};
} // namespace

template <class T>
struct MultiTuExternalTemplate {
  static constexpr int k = T::v;
};
