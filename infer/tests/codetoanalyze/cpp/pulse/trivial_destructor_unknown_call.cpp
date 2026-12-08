/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <map>

// A destructor defaulted on its first declaration is trivial and has no body, but its call is kept.
// DocIter's user copy constructor makes it not trivially copyable, so that call is still treated as
// a call to an unknown function that havocs everything reachable from the destroyed object. An
// iterator pointing back to its owner, returned by copy from the owner's lookups, is destroyed after
// each lookup, so the owner's fields are forgotten and `it != end()` no longer separates the end
// iterator from a found one. Every dereference goes through DocIter::operator*, a callee, and a
// past-end iterator is not checked across a call, so the guarded _ok reads are silent, and so are
// the FN_ controls that do dereference it. A cross-call check must keep the _ok reads silent.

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
  // A cross-call check that loses the end discriminator reports here, latent until a caller.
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

int value_guarded_ok() {
  Doc doc;
  fill_doc(&doc);
  return doc.value(1, 0);
}

int find_or_end_short_circuit_ok() {
  Doc doc;
  fill_doc(&doc);
  DocIter it = doc.find(2);
  if (it == doc.end() || *it < 0) {
    return 0;
  }
  return 1;
}

int FN_end_deref_bad() {
  Doc doc;
  fill_doc(&doc);
  return *doc.end();
}

int FN_deref_on_end_branch_bad() {
  Doc doc;
  fill_doc(&doc);
  DocIter it = doc.find(2);
  if (it == doc.end()) {
    return *it;
  }
  return 0;
}

// The same no-op on a plain holder, which is trivially copyable: destroying it must not forget what
// it points to.
struct Holder {
  int* target;
  ~Holder() = default;
};

// Control: a destructor defined elsewhere may write through the pointer.
struct Resetter {
  int* target;
  ~Resetter();
};

void defaulted_destructor_keeps_pointee_ok() {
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

// the holder's trivial destructor frees nothing, so the int leaks at the end of its scope
void defaulted_destructor_leaks_pointee_bad() { Holder holder{new int(1)}; }

void defaulted_destructor_pointee_deleted_ok() {
  Holder holder{new int(1)};
  delete holder.target;
}

struct FreeingHolder {
  int* target;
  ~FreeingHolder() { delete target; }
};

// control: a user destructor that frees the pointee
void user_destructor_frees_pointee_ok() { FreeingHolder holder{new int(1)}; }

} // namespace trivial_destructor_unknown_call
