/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Three locals named item share the coordinates of the expansion: one captured by the lambda, one
// that the lambda declares, and one declared after the lambda.
#define SHARED_BODY()                                                          \
  int* item = input;                                                           \
  auto read = [item] {                                                         \
    { int live = 0; int* item = &live; *item = 1; }                            \
    return *item;                                                              \
  };                                                                           \
  { int* item = nullptr; if (item) return *item; }                             \
  return read()

inline int rank_test(int* input) { SHARED_BODY(); }
