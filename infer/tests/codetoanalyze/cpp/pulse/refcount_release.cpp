/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// An object deletes itself when its decremented count reaches zero. A function
// that did not create the object does not know its count, so using it after
// adding and dropping a reference is an issue only for callers that pass an
// object with no reference at all: the issue is latent, as when the count
// itself is tested instead of the decremented value.

namespace refcount_release {

struct Counted {
  int refs;
  int value;
  void add_ref() { ++refs; }
  void release() {
    if (--refs == 0) {
      delete this;
    }
  }
};

struct Ref {
  Counted* ptr;
  explicit Ref(Counted* adopted) : ptr(adopted) {}
  Ref(const Ref& other) : ptr(other.ptr) {
    if (ptr) {
      ptr->add_ref();
    }
  }
  ~Ref() {
    if (ptr) {
      ptr->release();
    }
  }
  Counted* operator->() const { return ptr; }
  Counted* get() const { return ptr; }
};

int add_release_use_param_latent(Counted* p) {
  p->add_ref();
  p->release();
  return p->value;
}

struct Holder {
  Counted* held;
  int add_release_use_member_latent() {
    held->add_ref();
    held->release();
    return held->value;
  }
};

int read_value(Ref r) { return r->value; }

int pass_by_value_use_param_latent(const Ref& a) {
  read_value(a);
  return a->value;
}

int copy_drop_use_param_latent(const Ref& a) {
  {
    Ref b(a);
  }
  return a->value;
}

// the count is known

int add_release_use_created_ok() {
  Counted* p = new Counted{1, 0};
  p->add_ref();
  p->release();
  int v = p->value;
  p->release();
  return v;
}

int call_add_release_use_with_one_ref_ok() {
  Counted* p = new Counted{1, 0};
  int v = add_release_use_param_latent(p);
  p->release();
  return v;
}

int call_add_release_use_with_no_ref_bad() {
  Counted* p = new Counted{0, 0};
  return add_release_use_param_latent(p);
}

int release_too_many_bad() {
  Counted* p = new Counted{1, 0};
  p->release();
  return p->value;
}

int adopt_twice_bad() {
  Ref a(new Counted{1, 0});
  {
    Ref b(a.get()); // adopts the object without adding a reference
  }
  return a->value;
}

// A function that returns a counted object keeps a reference to it for the
// caller, so its count is positive. Pulse does not know this contract of an
// unknown function: the count is not in the precondition, no caller can fix it
// and the condition on it is dropped, so the issue is manifest.
Counted* unknown_counted();

int FP_add_release_use_unknown_ok() {
  Counted* p = unknown_counted();
  p->add_ref();
  p->release();
  return p->value;
}

// The latent issue of the callee depends on a count that this caller does not
// know either, so it is reported here, as in the test above.
int FP_call_add_release_use_with_unknown_ok() {
  return add_release_use_param_latent(unknown_counted());
}

// a callee returns null when a value computed from its arguments is a constant

struct Obj {
  int n;
  int* p;
};

int* null_if_one(Obj* o) {
  if (o->n == 1) {
    return nullptr;
  }
  return o->p;
}

int* null_if_minus_one_zero(Obj* o) {
  if (o->n - 1 == 0) {
    return nullptr;
  }
  return o->p;
}

int* null_if_decremented_zero(Obj* o) {
  if (--o->n == 0) {
    return nullptr;
  }
  return o->p;
}

int* null_if_plus_two_three(int k, Obj* o) {
  if (k + 2 == 3) {
    return nullptr;
  }
  return o->p;
}

int* null_if_minus_one_nonpositive(Obj* o) {
  if (o->n - 1 <= 0) {
    return nullptr;
  }
  return o->p;
}

int deref_null_if_one_latent(Obj* o) { return *null_if_one(o); }

int deref_null_if_minus_one_zero_latent(Obj* o) {
  return *null_if_minus_one_zero(o);
}

int deref_null_if_decremented_zero_latent(Obj* o) {
  return *null_if_decremented_zero(o);
}

// latent until a caller passes 1, as when the callee tests its argument itself
int deref_null_if_plus_two_three_latent(int k, Obj* o) {
  return *null_if_plus_two_three(k, o);
}

int* null_if_plus_two_three_or(int k, int* fallback) {
  if (k + 2 == 3) {
    return nullptr;
  }
  return fallback;
}

// FN because it's flagged only as latent: one path needs [b == 0] and the other
// one [b == 1], which together are every value of [b], but each path is latent
// on its own, as in the next test
int FN_nonlatent_null_for_every_bool_computed_bad(bool b) {
  int good = 0;
  int* first = null_if_plus_two_three_or(b + 1, &good);
  int* second = first ? null_if_plus_two_three_or(2 - b, &good) : nullptr;
  return *second;
}

int* null_if_zero_or(int k, int* fallback) {
  if (k == 0) {
    return nullptr;
  }
  return fallback;
}

int* null_if_one_or(int k, int* fallback) {
  if (k == 1) {
    return nullptr;
  }
  return fallback;
}

// FN for the same reason, with callees that test their arguments themselves
int FN_nonlatent_null_for_every_bool_bad(bool b) {
  int good = 0;
  int* first = null_if_zero_or(b, &good);
  int* second = first ? null_if_one_or(b, &good) : nullptr;
  return *second;
}

int deref_null_if_minus_one_nonpositive_latent(Obj* o) {
  return *null_if_minus_one_nonpositive(o);
}

int deref_null_if_minus_one_zero_bad() {
  Obj o{1, nullptr};
  return *null_if_minus_one_zero(&o);
}

int deref_null_if_plus_two_three_bad(Obj* o) {
  return *null_if_plus_two_three(1, o);
}

// One value held by two cells of the precondition is an assumption that they
// are aliases unless tests of the program made each cell constant (see
// [pre_heap_has_assumptions]). A test of a value computed from a cell does not
// count as a test of the cell for this.

struct Pair {
  int first;
  int second;
};

int pair_minus_one_tests_latent(Pair* pair) {
  if (pair->first - 1 == 0 && pair->second - 1 == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int pair_tests_bad(Pair* pair) {
  if (pair->first == 1 && pair->second == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct Bytes {
  unsigned char first;
  unsigned char second;
};

int impossible_bytes_minus_257_tests_ok(Bytes* bytes) {
  if (bytes->first - 257 == 0 && bytes->second - 257 == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the range of unsigned char is not used
int FP_impossible_bytes_tests_ok(Bytes* bytes) {
  if (bytes->first == 257 && bytes->second == 257) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct Two {
  Counted* a;
  Counted* b;
};

int shared_count_test_latent(Two* t) {
  if (t->a->refs != t->b->refs) {
    return 0;
  }
  if (t->a->refs == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int shared_count_minus_one_test_latent(Two* t) {
  if (t->a->refs != t->b->refs) {
    return 0;
  }
  if (t->a->refs - 1 == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int shared_count_decremented_test_latent(Two* t) {
  if (t->a->refs != t->b->refs) {
    return 0;
  }
  if (--t->a->refs == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int one_count_minus_one_test_bad(Counted* c) {
  if (c->refs - 1 == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

} // namespace refcount_release
