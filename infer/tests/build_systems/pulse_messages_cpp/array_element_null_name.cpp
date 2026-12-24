/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>

namespace array_element_null_name {

struct Img {
  int type;
  void* next;
};

struct Chain {
  Img* images;
  unsigned n;
};

// calloc can return null, so the two unchecked stores below can dereference
// null. When the index is a loop variable, the message names the index (`i`
// could be null) instead of the array `c->images`.
void store_in_loop_names_index_bad(Chain* c) {
  c->images = static_cast<Img*>(calloc(c->n, sizeof(Img)));
  for (unsigned i = 0; i < c->n; i++) {
    c->images[i].type = 1;
  }
}

// the same store at an index parameter names `c->images`
void store_at_index_param_bad(Chain* c, unsigned i) {
  if (i >= c->n) {
    return;
  }
  c->images = static_cast<Img*>(calloc(c->n, sizeof(Img)));
  c->images[i].type = 1;
}

// the loop after a successful allocation is not reported
void store_in_loop_after_check_ok(Chain* c) {
  c->images = static_cast<Img*>(calloc(c->n, sizeof(Img)));
  if (c->images == nullptr) {
    return;
  }
  for (unsigned i = 0; i < c->n; i++) {
    c->images[i].type = 1;
  }
}

} // namespace array_element_null_name
