/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <new>

int malloc_unchecked_ok() {
  int* p = (int*)malloc(sizeof(int));
  *p = 1;
  int r = *p;
  free(p);
  return r;
}

int calloc_unchecked_ok() {
  int* p = (int*)calloc(2, sizeof(int));
  p[1] = 1;
  int r = p[1];
  free(p);
  return r;
}

int realloc_unchecked_ok() {
  int* p = (int*)malloc(sizeof(int));
  int* q = (int*)realloc(p, 2 * sizeof(int));
  q[1] = 1;
  int r = q[1];
  free(q);
  return r;
}

int nothrow_new_unchecked_ok() {
  int* p = new (std::nothrow) int(1);
  int r = *p;
  delete p;
  return r;
}

void nothrow_new_leak_bad() {
  int* p = new (std::nothrow) int(1);
  *p = 2;
}

void realloc_leak_bad() {
  int* q = (int*)realloc(nullptr, sizeof(int));
  *q = 2;
}
