/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

extern void consume(int);
struct Pair { int first; int second; };

#define NESTED_BINDINGS()                                                       \
  do {                                                                         \
    auto [item, other] = Pair{42, 44};                                          \
    {                                                                          \
      auto [item, other] = Pair{43, 45};                                        \
      consume(item);                                                           \
      consume(other);                                                          \
    }                                                                          \
    consume(item);                                                             \
    consume(other);                                                            \
  } while (false)

void macro_structured_bindings_ok() { NESTED_BINDINGS(); }
