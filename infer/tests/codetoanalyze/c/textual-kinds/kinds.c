/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Each _ok dereferences null only on a path that the kind of an unsigned value makes impossible.

int unsigned_below_zero_ok(unsigned int u) {
  if (u < 0) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int unsigned_long_below_zero_ok(unsigned long u) {
  if (u < 0) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int unsigned_long_long_below_zero_ok(unsigned long long u) {
  if (u < 0) {
    int* p = 0;
    return *p;
  }
  return 0;
}

// The same guards on signed values are feasible.

int signed_below_zero_bad(int i) {
  if (i < 0) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int long_long_below_zero_bad(long long i) {
  if (i < 0) {
    int* p = 0;
    return *p;
  }
  return 0;
}

// Every kind as a parameter: the procedure and its report come back unchanged.

int all_kinds_bad(char c,
                  signed char sc,
                  unsigned char uc,
                  _Bool b,
                  short s,
                  unsigned short us,
                  int i,
                  unsigned int u,
                  long l,
                  unsigned long ul,
                  long long ll,
                  unsigned long long ull,
                  __int128 x,
                  unsigned __int128 ux,
                  float f,
                  double d,
                  long double ld) {
  int* p = 0;
  return *p;
}
