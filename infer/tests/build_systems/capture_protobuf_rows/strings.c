/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

/* string literals that are not UTF-8, or hold a NUL byte, are stored byte for byte */
const char* not_utf8_ok(void) { return "\xFF\x80"; }

const char* embedded_nul_ok(void) { return "a\0b\xFE"; }

/* the analysis of a protobuf capture still reports */
int null_dereference_bad(void) {
  int* p = 0;
  return *p;
}

/* a struct, so that the type environment has one to corrupt */
struct pair {
  int first;
  int second;
};

int first_ok(struct pair* p) { return p == 0 ? 0 : p->first; }

int guarded_ok(int* p) {
  if (!p) {
    return 0;
  }
  return *p;
}
