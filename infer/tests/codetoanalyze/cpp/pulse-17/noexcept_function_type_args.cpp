/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Since C++17 a non-throwing exception specification is part of a function type, so a class
// template specialized on R(A...) and one specialized on R(A...) noexcept are two classes with
// their own fields. When the two shared one name, the specialization used second got the fields
// of the one used first, so both orders are covered.

namespace noexcept_function_type_args {

// translating these first caches int() and int() noexcept as ordinary function types, which the
// template arguments of the same types further down must not reuse
int plain_int_fn() { return 0; }
int nothrow_int_fn() noexcept { return 0; }
auto plain_int_address() { return &plain_int_fn; }
auto nothrow_int_address() { return &nothrow_int_fn; }

template <class Sig>
struct Fn;

template <class R, class... A>
struct Fn<R(A...)> {
  int* p;
};

template <class R, class... A>
struct Fn<R(A...) noexcept> {
  int a;
  int x;
};

// the plain specialization is used first
int plain_value_init_null_deref_bad() {
  Fn<void()> f{};
  return *f.p;
}

int noexcept_value_init_zero_branch_bad() {
  Fn<void() noexcept> f{};
  if (f.x == 0) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

Fn<void() noexcept> make_noexcept_fn() { return Fn<void() noexcept>(); }

// x is zero, so the branch is dead
int noexcept_returned_zeroes_field_ok() {
  Fn<void() noexcept> f = make_noexcept_fn();
  if (f.x != 0) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

template <class Sig>
struct NoexceptFirst;

template <class R, class... A>
struct NoexceptFirst<R(A...)> {
  int* p;
};

template <class R, class... A>
struct NoexceptFirst<R(A...) noexcept> {
  int a;
  int x;
};

// the noexcept specialization is used first
int noexcept_first_zero_branch_bad() {
  NoexceptFirst<void() noexcept> f{};
  if (f.x == 0) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// p is null, so the branch is dead
int plain_value_init_nulls_field_ok() {
  NoexceptFirst<void()> f{};
  if (f.p != nullptr) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int plain_after_noexcept_null_deref_bad() {
  NoexceptFirst<void()> f{};
  return *f.p;
}

// the noexcept specialization holds the plain one by value, which made the shared type contain
// itself and gave up the procedure
template <class Sig>
struct Wrapper;

template <class R, class... A>
struct Wrapper<R(A...)> {
  int* p;
};

template <class R, class... A>
struct Wrapper<R(A...) noexcept> {
  Wrapper<R(A...)> impl_;
};

int wrapper_value_init_null_deref_bad() {
  Wrapper<void() noexcept> w{};
  return *w.impl_.p;
}

// the same after the function types were translated above
int primed_wrapper_value_init_null_deref_bad() {
  Wrapper<int() noexcept> w{};
  return *w.impl_.p;
}

// defined in noexcept_function_type_args_callee.cpp, where only the noexcept one returns null
template <class Sig>
struct Callback {
  int* get() const;
};

template <>
int* Callback<int() noexcept>::get() const;

template <>
int* Callback<int()>::get() const;

int primed_other_unit_null_deref_bad() {
  Callback<int() noexcept> c;
  return *c.get();
}

int primed_other_unit_non_null_ok() {
  Callback<int()> c;
  return *c.get();
}

// a record reached again through a function-type template argument of its own field
template <class Sig>
struct Slot {
  Sig* fn;
};

struct Node {
  Slot<void(Node&)> on_visit;
  Slot<void(Node&) noexcept> on_visit_nothrow;
  int* value;
};

int self_referring_record_null_deref_bad() {
  Node n{};
  return *n.value;
}

// arrays of function pointers as template arguments: the element keeps its signature too, whether
// or not the same function pointer type was used as a template argument before
template <class T>
struct Seed {
  int n;
};

int seed_function_pointer_arguments() { return Seed<int (*)()>{}.n + Seed<long (*)()>{}.n; }

template <class T>
struct ArrayWrap;

template <>
struct ArrayWrap<int (*[1])()> {
  int* p;
};

template <>
struct ArrayWrap<long (*[1])()> {
  ArrayWrap<int (*[1])()> inner;
};

int seeded_array_value_init_null_deref_bad() {
  ArrayWrap<long (*[1])()> x{};
  return *x.inner.p;
}

int seeded_array_value_init_nulls_field_ok() {
  ArrayWrap<long (*[1])()> x{};
  if (x.inner.p != nullptr) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

template <>
struct ArrayWrap<short (*[1])()> {
  int* p;
};

template <>
struct ArrayWrap<char (*[1])()> {
  ArrayWrap<short (*[1])()> inner;
};

int unseeded_array_value_init_null_deref_bad() {
  ArrayWrap<char (*[1])()> x{};
  return *x.inner.p;
}

template <>
struct ArrayWrap<unsigned (*[1])()> {
  int* p;
};

template <>
struct ArrayWrap<unsigned (*[1])() noexcept> {
  ArrayWrap<unsigned (*[1])()> inner;
};

int noexcept_array_value_init_null_deref_bad() {
  ArrayWrap<unsigned (*[1])() noexcept> x{};
  return *x.inner.p;
}

} // namespace noexcept_function_type_args
