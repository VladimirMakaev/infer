/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// cpp/pulse/aggregate_bases.cpp covers aggregates whose bases are distinct
namespace repeated_base_aggregate {

struct Shared {
  int n;
};

struct Left : Shared {};

struct Right : Shared {};

struct Diamond : Left, Right {};

struct DiamondWithOwnField : Left, Right {
  int own;
};

// Left and Right each hold a copy of Shared, but the fields of both copies have the same names, so
// an aggregate initializer cannot store into one copy without the other: the copies are left
// uninitialized instead of the right one's value overwriting the left one's, and reading one also
// reports an uninitialized value.
int diamond_left_copy_bad() {
  Diamond value{{{1}}, {{0}}};
  int* ptr = nullptr;
  return static_cast<Left&>(value).n == 1 ? *ptr : 0;
}

int diamond_with_own_field_left_copy_bad() {
  DiamondWithOwnField value{{{1}}, {{0}}, 7};
  int* ptr = nullptr;
  return static_cast<Left&>(value).n == 1 ? *ptr : 0;
}

// The class's own fields are still initialized.
int diamond_with_own_field_own_ok() {
  DiamondWithOwnField value{{{1}}, {{0}}, 7};
  int* ptr = nullptr;
  return value.own == 7 ? 0 : *ptr;
}

// The left copy is 1, but SIL cannot tell the copies apart, so it is not known.
int FP_diamond_left_copy_ok() {
  Diamond value{{{1}}, {{0}}};
  int* ptr = nullptr;
  return static_cast<Left&>(value).n == 0 ? *ptr : 0;
}

} // namespace repeated_base_aggregate
