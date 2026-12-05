/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

/* Array lengths at the boundary of the file's integers (sections 3 and 5.3): 2^53-1 is written,
   2^53 makes the type absent and the record opaque, also for a record only the file's types hold. */

struct fits {
  unsigned char bytes[9007199254740991ULL];
};

struct huge {
  unsigned char bytes[9007199254740992ULL];
};

int fits_first(struct fits* f) { return f->bytes[0]; }

int huge_first(struct huge* h) { return h->bytes[0]; }

/* reached only through holder's field: no procedure names it */
struct held {
  unsigned char bytes[9007199254740992ULL];
};

struct holder {
  struct held* h;
  int k;
};

int holder_k(struct holder* o) { return o->k; }
