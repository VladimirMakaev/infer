/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

extern void consume(int);

#define FIRSTPRIVATE_LOCAL()                                                    \
  do {                                                                         \
    int item = 42;                                                             \
    _Pragma("omp parallel firstprivate(item)")                                 \
    {                                                                          \
      item = 43;                                                               \
      consume(item);                                                           \
    }                                                                          \
    consume(item);                                                             \
  } while (false)

void macro_firstprivate_local_ok() { FIRSTPRIVATE_LOCAL(); }
