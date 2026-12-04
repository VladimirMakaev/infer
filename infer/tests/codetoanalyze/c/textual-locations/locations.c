// Copyright (c) Facebook, Inc. and its affiliates.
//
// This source code is licensed under the MIT license found in the
// LICENSE file in the root directory of this source tree.

// The reports of the round trip name this file and these lines, as the native ones do.

int deref_null_bad(void) {
  int* p = 0;
  return *p;
}

int deref_ok(int* q) { return q == 0 ? 0 : *q; }
