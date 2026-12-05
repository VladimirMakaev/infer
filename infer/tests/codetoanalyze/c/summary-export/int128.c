/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

/* 128-bit integers: a field, formals, a pointer to one. The format has no 128-bit kind
   (section 5.3): a frontend that records the kind leaves the type out where it would appear;
   the clang frontend of this version records __int128 as int. */

struct wide {
  __int128 v;
  unsigned __int128 u;
  int k;
};

int wide_k(struct wide* w) { return w->k; }

__int128 twice(__int128 x) { return x + x; }

unsigned __int128 half(unsigned __int128 x) { return x / 2; }

unsigned __int128* first_u(unsigned __int128* p) { return p; }

__int128 zero128(void) { return 0; }
