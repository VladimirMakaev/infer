/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <cstdlib>
#include <map>

namespace trivial_destructor_owner {

// Destroying an object whose destructor is defaulted on its first declaration
// does nothing, so it must not forget what the object points to.
struct Holder {
  int* target;
  ~Holder() = default;
};

// A destructor defined elsewhere may write through the pointer.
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

// Defaulted, but not trivial: destroying it destroys the member.
struct ResetterOwner {
  Resetter resetter;
  ~ResetterOwner() = default;
};

void defaulted_destructor_of_member_may_write_pointee_bad() {
  int x = 0;
  { ResetterOwner owner{{&x}}; }
  if (x != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

// Deleting an object runs its destructor first: a trivial one releases nothing it points to.
struct Buffer {
  int* data;
  ~Buffer() = default;
};

struct Releaser {
  int* data;
  ~Releaser(); // may free data
};

void delete_trivially_destructible_owner_leaks_bad() {
  Buffer* buffer = new Buffer{(int*)malloc(sizeof(int))};
  delete buffer;
}

void delete_owner_with_unknown_destructor_ok() {
  Releaser* releaser = new Releaser{(int*)malloc(sizeof(int))};
  delete releaser;
}

// An iterator that points back to its owner, returned by copy from the
// owner's lookups: each lookup destroys a local iterator.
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

int read_if_not_end(const Doc& doc, const DocIter& it) {
  if (it != doc.end()) {
    return *it;
  }
  return 0;
}

int read_unguarded(const DocIter& it) { return *it; }

int helper_checks_end_ok() {
  Doc doc;
  fill_doc(&doc);
  return read_if_not_end(doc, doc.find(3));
}

int end_deref_bad() {
  Doc doc;
  fill_doc(&doc);
  return *doc.end();
}

int end_to_unguarded_helper_bad() {
  Doc doc;
  fill_doc(&doc);
  return read_unguarded(doc.end());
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

} // namespace trivial_destructor_owner
