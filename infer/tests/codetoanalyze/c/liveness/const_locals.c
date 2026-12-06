/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// In C a const variable is never an integer constant expression, so no use of
// a const local is a compile-time use of its value.

void consume(int);

// the controlling expression of _Generic is not evaluated: only its type matters
void generic_controlling_expression_bad(void) {
  const int batch_size = 42;
  consume(_Generic(batch_size, int: 99, default: 98));
}

void typeof_only_bad(void) {
  const int batch_size = 42;
  typedef __typeof__(batch_size) Batch;
  consume((Batch)99);
}

void unused_bad(void) {
  const int batch_size = 42;
  consume(99);
}

void runtime_read_ok(void) {
  const int batch_size = 42;
  consume(batch_size);
}
