/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// an application function with the name of a library function, defined in
// another translation unit, is not the library function
int rand(...);

void rand_lookalike_twice_same_ok() {
  if (rand() != rand()) {
    int* p = nullptr;
    *p = 42;
  }
}
