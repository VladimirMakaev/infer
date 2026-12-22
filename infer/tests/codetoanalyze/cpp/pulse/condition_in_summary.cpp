/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A null pointer returned by a callee under a condition on the caller's values makes the
// dereference latent in the caller, until a call site makes the condition true. These conditions
// must survive the creation of the callee's summary.

namespace condition_in_summary {

// the condition equates [first] with a value defined from it: it means [count == 0]
struct Span {
  long first;
  long count;
};

int* pick(const Span& s, int* p) {
  long last = s.first + s.count;
  if (s.first == last) {
    return nullptr;
  }
  return p;
}

int deref_pick_latent(const Span& s, int* p) { return *pick(s, p); }

int deref_pick_empty_bad() {
  Span s{3, 0};
  int x = 0;
  return deref_pick_latent(s, &x);
}

int deref_pick_nonempty_ok() {
  Span s{3, 2};
  int x = 0;
  return deref_pick_latent(s, &x);
}

// the condition compares a field with a constant argument of the callee
struct Table {
  int size;
  int* slots;
};

int* field_or_null(const Table& t, int field) {
  if (field < t.size) {
    return t.slots;
  }
  return nullptr;
}

int* entries(const Table& t) { return field_or_null(t, 4); }

int deref_entries_latent(const Table& t) { return *entries(t); }

int deref_entries_absent_bad() {
  int x = 0;
  Table t{2, &x};
  return deref_entries_latent(t);
}

int deref_entries_present_ok() {
  int x = 0;
  Table t{8, &x};
  return deref_entries_latent(t);
}

// the condition compares a global with a constant argument of a callee
int g_level;

bool enabled(int level) { return level >= g_level; }

int* get_if_enabled(int* p) {
  if (enabled(3)) {
    return p;
  }
  return nullptr;
}

int deref_if_enabled_latent(int* p) { return *get_if_enabled(p); }

int deref_if_enabled_disabled_bad() {
  int x = 0;
  g_level = 5;
  return deref_if_enabled_latent(&x);
}

int deref_if_enabled_enabled_ok() {
  int x = 0;
  g_level = 1;
  return deref_if_enabled_latent(&x);
}

// the condition compares the result of an unknown lookup with a constant member
struct Registry {
  static constexpr int kMissing = 255;
  int value;
  int index_of(int key) const;
  const int* find(int key) const {
    int i = index_of(key);
    if (i != kMissing) {
      return &value;
    }
    return nullptr;
  }
};

int deref_find_latent(const Registry& r) { return *r.find(1); }

} // namespace condition_in_summary
