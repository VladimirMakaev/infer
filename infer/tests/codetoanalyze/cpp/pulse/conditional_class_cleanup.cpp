/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The result object of a class-typed conditional is destroyed at the end of the
// full-expression once a branch has constructed it, whatever expression wraps
// the temporary that the branch binds.

namespace conditional_class_cleanup {

struct Owner {
  int* p;
  explicit Owner(int* p) : p(p) {}
  Owner(const Owner& other) : p(other.p) {}
  ~Owner() { delete p; }
  explicit operator bool() const { return p != nullptr; }
};

void sink(Owner owner) {}

int direct_branches_bad(bool b) {
  int* p = new int(3);
  sink(b ? Owner(p) : Owner(p));
  return *p;
}

int static_cast_branches_bad(bool b) {
  int* p = new int(3);
  sink(b ? static_cast<Owner>(p) : static_cast<Owner>(p));
  return *p;
}

int c_style_cast_branches_bad(bool b) {
  int* p = new int(3);
  sink(b ? (Owner)p : (Owner)p);
  return *p;
}

int discarded_conditional_bad(bool b) {
  int* p = new int(3);
  b ? static_cast<Owner>(p) : static_cast<Owner>(p);
  return *p;
}

int throw_or_static_cast_bad(bool b) {
  int* p = new int(3);
  sink(b ? throw 1 : static_cast<Owner>(p));
  return *p;
}

int binary_conditional_bad() {
  int* p = new int(3);
  Owner empty(nullptr);
  sink(empty ?: Owner(p));
  return *p;
}

int binary_conditionals_in_branches_bad(bool b) {
  int* p = new int(3);
  Owner empty(nullptr);
  sink(b ? (empty ?: Owner(p)) : (empty ?: Owner(p)));
  return *p;
}

// the destructor makes the pointer valid
struct Assign {
  int** dst;
  explicit Assign(int** dst) : dst(dst) {}
  ~Assign() {
    static int value = 9;
    *dst = &value;
  }
};

void use_assign(Assign assign) {}

int destructor_initializes_ok(bool b) {
  int* p = nullptr;
  use_assign(b ? static_cast<Assign>(&p) : static_cast<Assign>(&p));
  return *p;
}

int destructor_initializes_direct_ok(bool b) {
  int* p = nullptr;
  use_assign(b ? Assign(&p) : Assign(&p));
  return *p;
}

// The temporary a branch passes to the constructor of the result object is
// constructed first, so it is destroyed after the result object.
struct Write {
  int* p;
  explicit Write(int* p) : p(p) {}
  ~Write() { *p = 7; }
};

struct Delete {
  int* p;
  explicit Delete(int* p) : p(p) {}
  ~Delete() { delete p; }
};

struct DeleteOuter {
  int* p;
  explicit DeleteOuter(const Write& inner) : p(inner.p) {}
  ~DeleteOuter() { delete p; }
};

struct WriteOuter {
  int* p;
  explicit WriteOuter(const Delete& inner) : p(inner.p) {}
  ~WriteOuter() { *p = 7; }
};

void outer_deletes_first_bad(bool b) {
  int* p = new int(1);
  b ? DeleteOuter(Write(p)) : DeleteOuter(Write(p));
}

// The temporaries of a full-expression are destroyed in the order of their
// names, not in the reverse order of their construction: here Delete goes
// first.
void FP_outer_writes_first_ok(bool b) {
  int* p = new int(1);
  b ? WriteOuter(Delete(p)) : WriteOuter(Delete(p));
}

void outer_writes_first_or_throw_ok(bool b) {
  int* p = b ? new int(1) : nullptr;
  b ? WriteOuter(Delete(p)) : throw 1;
}

// each evaluation of a default argument has its own temporaries
struct Bump {
  int* count;
  explicit Bump(int* count) : count(count) {}
  ~Bump() { ++*count; }
};

int* default_count;
bool default_selector;
void bump(Bump arg = default_selector ? Bump(default_count)
                                      : Bump(default_count)) {}

int default_argument_twice_ok() {
  int count = 0;
  default_count = &count;
  bump(), bump();
  int* p = new int(3);
  if (count == 1) {
    delete p;
  }
  int result = *p;
  delete p;
  return result;
}

} // namespace conditional_class_cleanup
