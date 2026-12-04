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

// A lambda in a default argument: every caller evaluates its init-capture, and its call operator
// declares a same-named local at the same coordinates.
#define DEFAULT_BODY(CAPTURE)                                                  \
  [item = static_cast<int*>(CAPTURE)] {                                        \
    { int live = 0; int* item = &live; *item = 1; }                            \
    return *item;                                                              \
  }()

inline int default_rank_test(int value = DEFAULT_BODY(nullptr)) { return value; }

// Two block-scope declarations of one function can give its parameter different defaults, written
// by one macro: they must keep distinct names. A later redeclaration (in tu_b only) inherits a
// default without writing it, which must not change its names.
extern int shared_live;
#define BLOCK_DEFAULT(CAPTURE) [item = static_cast<int*>(CAPTURE)] { return *item; }()
#define TWO_BLOCK_DEFAULTS(FIRST, SECOND)                                      \
  int total = 0;                                                               \
  { extern int block_scope_f(int value = BLOCK_DEFAULT(FIRST)); total += block_scope_f(); } \
  { extern int block_scope_f(int value = BLOCK_DEFAULT(SECOND)); total += block_scope_f(); } \
  return total

inline int two_block_defaults_bad() { TWO_BLOCK_DEFAULTS(&shared_live, nullptr); }

int inherited_default(int value = BLOCK_DEFAULT(nullptr));

// A local class shadowing another one writes a default member initializer at the same coordinates:
// both must keep distinct names in the function that evaluates them.
#define SHADOWING_FIELDS(OUTER, INNER)                                         \
  struct Box { int value = ({ int* item = (OUTER); item != nullptr; }); };     \
  using Outer = Box;                                                           \
  {                                                                            \
    struct Box { int value = ({ int* item = (INNER); Outer{}.value + *item; }); }; \
    return Box{}.value;                                                        \
  }

inline int shadowing_fields_bad() { SHADOWING_FIELDS(&shared_live, nullptr) }
