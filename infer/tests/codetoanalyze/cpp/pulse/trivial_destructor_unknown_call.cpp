/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <map>

// Known false positives. A destructor defaulted on its first declaration is trivial, so it has no
// body, but it is not implicit, and its call is kept and treated as a call to an unknown function:
// everything reachable from the destroyed object is havocked. An iterator that points back to its
// owner and is returned by copy from the owner's lookups is destroyed after each lookup, so the
// owner's fields are forgotten, the `it != end()` check no longer separates the end iterator from
// a found one, and the guarded dereference is reported as an end-of-collection access. The FP_
// rows disappear when a call to a bodiless trivial destructor does nothing; the _bad controls,
// which dereference the end iterator, must stay reported.

namespace trivial_destructor_unknown_call {

struct Doc;

struct DocIter {
  const Doc* owner;
  std::map<int, int>::const_iterator it;
  explicit DocIter(const Doc* o) : owner(o), it() {}
  DocIter(const DocIter& other) : owner(other.owner), it(other.it) {}
  ~DocIter() = default;
  void set_end();
  bool operator==(const DocIter& other) const { return it == other.it; }
  bool operator!=(const DocIter& other) const { return !(*this == other); }
  const int& operator*() const { return it->second; }
};

struct Doc {
  int kind; // 1 for a map
  std::map<int, int>* items;

  bool is_map() const { return kind == 1; }
  DocIter end() const {
    DocIter result(this);
    result.set_end();
    return result;
  }
  DocIter find(int key) const {
    auto result = end();
    if (is_map()) {
      result.it = items->find(key);
    }
    return result;
  }
  // The FP surfaces here as a latent issue, made manifest in its caller.
  int value(int key, const int& fallback) const {
    if (is_map()) {
      const auto& it = find(key);
      if (it != end()) {
        return *it;
      }
      return fallback;
    }
    return -1;
  }
};

void DocIter::set_end() {
  if (owner->kind == 1) {
    it = owner->items->end();
  }
}

void fill_doc(Doc* doc);

int FP_value_guarded_ok() {
  Doc doc;
  fill_doc(&doc);
  return doc.value(1, 0);
}

int FP_find_or_end_short_circuit_ok() {
  Doc doc;
  fill_doc(&doc);
  DocIter it = doc.find(2);
  if (it == doc.end() || *it < 0) {
    return 0;
  }
  return 1;
}

int end_deref_bad() {
  Doc doc;
  fill_doc(&doc);
  return *doc.end();
}

int deref_on_end_branch_bad() {
  Doc doc;
  fill_doc(&doc);
  DocIter it = doc.find(2);
  if (it == doc.end()) {
    return *it;
  }
  return 0;
}

// The same no-op on a plain holder: destroying it must not forget what it points to.
struct Holder {
  int* target;
  ~Holder() = default;
};

// Control: a destructor defined elsewhere may write through the pointer.
struct Resetter {
  int* target;
  ~Resetter();
};

void FP_defaulted_destructor_keeps_pointee_ok() {
  int x = 0;
  { Holder holder{&x}; }
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void unknown_destructor_may_write_pointee_bad() {
  int x = 0;
  { Resetter resetter{&x}; }
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

} // namespace trivial_destructor_unknown_call
