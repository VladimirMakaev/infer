/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

/* Compiled in several versions; the more local variables, the later the stored attributes of
   [twice] sort. */

void old_helper(int* p);
void first_helper(int* p);
void second_helper(int* p);

#if VARIANT == 0
/* 400 more procedures, so that the list of the procedures of the file can be made too large to
   store, which stores it empty */
#define FILLER(n) \
  int filler_function_##n(void) { return n; }
#define FILLERS(n) \
  FILLER(n##0)     \
  FILLER(n##1)     \
  FILLER(n##2)     \
  FILLER(n##3)     \
  FILLER(n##4)     \
  FILLER(n##5)     \
  FILLER(n##6)     \
  FILLER(n##7)     \
  FILLER(n##8)     \
  FILLER(n##9)
#define FILLERS_10(n) \
  FILLERS(n##0)       \
  FILLERS(n##1)       \
  FILLERS(n##2)       \
  FILLERS(n##3)       \
  FILLERS(n##4)       \
  FILLERS(n##5)       \
  FILLERS(n##6)       \
  FILLERS(n##7)       \
  FILLERS(n##8)       \
  FILLERS(n##9)
FILLERS_10(1)
FILLERS_10(2)
FILLERS_10(3)
FILLERS_10(4)

int twice(void) {
  int a = 1;
  int b = 2;
  int c = 3;
  int d = 4;
  int e = 5;
  old_helper(&a);
  return a + b + c + d + e;
}
#elif VARIANT == 1
int twice(void) {
  int a = 1;
  int b = 2;
  first_helper(&a);
  return a + b;
}
#elif VARIANT == 2
int twice(void) {
  int a = 1;
  second_helper(&a);
  return a;
}
#else
/* this version does not define [twice] */
#endif
