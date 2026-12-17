/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A portable C library compiled into the same capture as its callers. Its
// strcmp is strncmp with no length limit, so analysing these bodies at a call
// site would require every argument to be readable up to SIZE_MAX.

typedef unsigned long size_t;

int strncmp(const char* s1, const char* s2, size_t n) {
  for (size_t i = 0; i < n; i++) {
    if (s1[i] != s2[i] || s1[i] == 0) {
      return (unsigned char)s1[i] - (unsigned char)s2[i];
    }
  }
  return 0;
}

int strcmp(const char* s1, const char* s2) {
  return strncmp(s1, s2, (size_t)-1);
}
