/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Included by two translation units: each local must get the same name in both captures.

#define DECLARE_ITEM(VALUE) int* item = VALUE

inline int read_through_lambda(int* value) {
  DECLARE_ITEM(value);
  auto read = [item] { return *item; };
  return read();
}

#define SHADOWED_ITEM(OUTER)                                                   \
  int* item = OUTER;                                                           \
  { int live = 0; int* item = &live; *item = 1; }                              \
  return *item

inline int read_shadowed(int* outer) { SHADOWED_ITEM(outer); }

extern void use_item(int);

// A lambda in a default member initializer, with a constructor template that has a local of the
// same name at the same coordinates: only macro_locals_tu_a.cpp instantiates the constructor,
// which repeats the initializer, and the lambda's local must get the same name in both units.
#define DECLARE_ENTITY                                                         \
  struct MacroEntity {                                                         \
    template <class T> explicit MacroEntity(T) { int item = 0; use_item(item); } \
    int member = [] { int* item = nullptr; return *item; }();                  \
    MacroEntity() = default;                                                   \
  };

DECLARE_ENTITY
