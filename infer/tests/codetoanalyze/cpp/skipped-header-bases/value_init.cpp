/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "lib/skipped.h"

// Value-initialization zero-initializes every field of Holder, Header's included through Impl:
// the frontend writes them by the field list of Holder's type, under Header's name, but nothing
// here names the type Header (a member access through the derived-to-base cast would). Header's
// record must still be in this file's type environment (tenv.exp).

int value_init_key_zero_bad() {
  Holder* h = new Holder();
  int* p = nullptr;
  int r = 0;
  if (h->impl.key == 0) {
    r = *p; // key is zero-initialized
  }
  delete h;
  return r;
}

int value_init_key_nonzero_ok() {
  Holder* h = new Holder();
  int* p = nullptr;
  int r = 0;
  if (h->impl.key != 0) {
    r = *p;
  }
  delete h;
  return r;
}
