/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// a sum of 1000 terms without parentheses: 999 nested additions, which the
// frontend reads and translates recursively
#define TERMS10(x) x + x + x + x + x + x + x + x + x + x
#define TERMS100(x)                                                     \
  TERMS10(x) + TERMS10(x) + TERMS10(x) + TERMS10(x) + TERMS10(x) +     \
      TERMS10(x) + TERMS10(x) + TERMS10(x) + TERMS10(x) + TERMS10(x)
#define TERMS1000(x)                                                    \
  TERMS100(x) + TERMS100(x) + TERMS100(x) + TERMS100(x) + TERMS100(x) + \
      TERMS100(x) + TERMS100(x) + TERMS100(x) + TERMS100(x) + TERMS100(x)

// captured and reported with the default stack; with a 32 KB OCaml stack the
// capture of this file raises, and infer reports the file instead
int null_dereference_in_deep_sum_bad() {
  int* p = 0;
  return TERMS1000(*p);
}
