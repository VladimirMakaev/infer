/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>

// A class that inherits the same non-virtual base twice, through two
// intermediate bases: it has two [Tag] subobjects, each with a field [kind].
struct Tag {
  unsigned char kind;
};

template <int N>
struct TagN : Tag {};

struct Entry : TagN<0>, TagN<1> {
  int number;
};

int first_kind(const Entry& entry) {
  return static_cast<const TagN<0>&>(entry).kind;
}

int number_of(const Entry& entry) { return entry.number; }

// never returns: its callers in other files rely on it
void die() { exit(1); }

int null_deref_bad(const Entry& entry) {
  int* p = nullptr;
  return *p + entry.number;
}

int deref_after_die_here_ok() {
  int* p = nullptr;
  die();
  return *p;
}
