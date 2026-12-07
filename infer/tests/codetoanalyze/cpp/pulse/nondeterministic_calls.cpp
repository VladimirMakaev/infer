/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdio>
#include <cstdlib>

// the C library functions, reached from C++, may return a different value on
// each call
void std_rand_twice_differ_bad() {
  if (std::rand() != std::rand()) {
    int* p = nullptr;
    *p = 42;
  }
}

void getchar_twice_differ_bad() {
  if (getchar() != getchar()) {
    int* p = nullptr;
    *p = 42;
  }
}

// application functions with the names of library functions, defined in
// another translation unit, are not the library functions
int rand(...);
int getchar(...);

void rand_overload_twice_same_ok() {
  auto f = static_cast<int (*)(...)>(&rand);
  if (f() != f()) {
    int* p = nullptr;
    *p = 42;
  }
}

void getchar_overload_twice_same_ok() {
  auto f = static_cast<int (*)(...)>(&getchar);
  if (f() != f()) {
    int* p = nullptr;
    *p = 42;
  }
}
