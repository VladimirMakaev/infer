/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Specializations whose names do not tell them apart: an argument of a type of
// an anonymous namespace (one type per translation unit), and a typed null,
// which prints as nullptr whatever its type. The two units including this
// header give MULTI_TU_AUTO_INDEX different values and use null pointers of
// different types; each reads its own constants.
namespace {
enum class MultiTuLocalEnum { tag };
struct MultiTuLocalType {};
} // namespace

template <auto>
struct MultiTuEnumArg;

template <>
struct MultiTuEnumArg<MultiTuLocalEnum::tag> {
  static constexpr int value = MULTI_TU_AUTO_INDEX;
};

template <auto>
struct MultiTuNullArg;

template <>
struct MultiTuNullArg<static_cast<MultiTuLocalType*>(nullptr)> {
  static constexpr int value = MULTI_TU_AUTO_INDEX;
};

template <auto P>
struct MultiTuTypedNull {
  static constexpr int value = sizeof(*P);
};
