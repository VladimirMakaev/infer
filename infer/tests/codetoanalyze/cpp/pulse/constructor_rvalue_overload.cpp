/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <functional>
#include <memory>
#include <utility>
#include <vector>

// The constructor a model runs for [std::make_shared] is picked by overload
// resolution among the captured constructors: an rvalue argument must select
// the move constructor, whatever the order the two are declared in, and fall
// back to the copy constructor only when there is no move constructor.
namespace constructor_rvalue_overload {

struct Tagged {
  int n;
  Tagged() : n(1) {}
  Tagged(const Tagged&) : n(0) {}
  Tagged(Tagged&&) : n(7) {}
};

struct MoveFirst {
  int n;
  MoveFirst() : n(1) {}
  MoveFirst(MoveFirst&&) : n(7) {}
  MoveFirst(const MoveFirst&) : n(0) {}
};

int make_shared_rvalue_selects_move_ok() {
  Tagged t;
  auto p = std::make_shared<Tagged>(std::move(t));
  if (p->n != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_rvalue_move_declared_first_ok() {
  MoveFirst t;
  auto p = std::make_shared<MoveFirst>(std::move(t));
  if (p->n != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_lvalue_selects_copy_ok() {
  Tagged t;
  auto p = std::make_shared<Tagged>(t);
  if (p->n != 0) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_rvalue_moved_bad() {
  Tagged t;
  auto p = std::make_shared<Tagged>(std::move(t));
  if (p->n == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

struct MoveNulls {
  int* p;
  explicit MoveNulls(int* q) : p(q) {}
  MoveNulls(const MoveNulls& other) : p(other.p) {}
  MoveNulls(MoveNulls&&) : p(nullptr) {}
};

int make_shared_rvalue_move_nulls_bad() {
  int x = 0;
  MoveNulls m(&x);
  auto s = std::make_shared<MoveNulls>(std::move(m));
  return *s->p;
}

int make_shared_lvalue_copy_keeps_ok() {
  int x = 0;
  MoveNulls m(&x);
  auto s = std::make_shared<MoveNulls>(m);
  return *s->p;
}

int make_shared_field_set_null_bad() {
  int x = 0;
  MoveNulls m(&x);
  auto s = std::make_shared<MoveNulls>(m);
  s->p = nullptr;
  return *s->p;
}

struct CopyOnly {
  int* p;
  explicit CopyOnly(int* q) : p(q) {}
  CopyOnly(const CopyOnly&) : p(nullptr) {}
};

int make_shared_rvalue_falls_back_to_copy_bad() {
  int x = 0;
  CopyOnly c(&x);
  auto s = std::make_shared<CopyOnly>(std::move(c));
  return *s->p;
}

int make_shared_lvalue_copy_nulls_bad() {
  int x = 0;
  CopyOnly c(&x);
  auto s = std::make_shared<CopyOnly>(c);
  return *s->p;
}

struct CopyOnlyTagged {
  int n;
  CopyOnlyTagged() : n(1) {}
  CopyOnlyTagged(const CopyOnlyTagged&) : n(7) {}
};

int make_shared_rvalue_copy_only_ok() {
  CopyOnlyTagged t;
  auto p = std::make_shared<CopyOnlyTagged>(std::move(t));
  if (p->n != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

struct Argument {};

struct Marker {};

// A non-const lvalue reference cannot bind an rvalue: the const one is
// selected.
struct ConstOrMutable {
  int tag;
  explicit ConstOrMutable(const Argument&) : tag(7) {}
  explicit ConstOrMutable(Argument&) : tag(0) {}
};

int make_shared_rvalue_skips_mutable_reference_bad() {
  Argument a;
  auto p = std::make_shared<ConstOrMutable>(std::move(a));
  if (p->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_rvalue_skips_mutable_reference_ok() {
  Argument a;
  auto p = std::make_shared<ConstOrMutable>(std::move(a));
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// A class parameter taken by value binds an rvalue.
struct ByValue {
  int tag;
  explicit ByValue(Argument) : tag(7) {}
};

int make_shared_rvalue_by_value_bad() {
  Argument a;
  auto p = std::make_shared<ByValue>(std::move(a));
  if (p->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_rvalue_by_value_ok() {
  Argument a;
  auto p = std::make_shared<ByValue>(std::move(a));
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// Each argument binds on its own: a const reference and a by-value parameter.
struct ConstRefAndByValue {
  int* p;
  ConstRefAndByValue(const Argument&, Marker) : p(nullptr) {}
};

int make_shared_two_rvalues_bad() {
  Argument a;
  Marker m;
  return *std::make_shared<ConstRefAndByValue>(std::move(a), std::move(m))->p;
}

// Binding the closure's own type beats converting it to std::function.
auto closure = [] {};
using Closure = decltype(closure);

struct ExactOrConversion {
  int tag;
  explicit ExactOrConversion(const Closure&) : tag(7) {}
  explicit ExactOrConversion(std::function<void()>&&) : tag(0) {}
};

int make_shared_closure_rvalue_exact_bad() {
  Closure f = closure;
  auto p = std::make_shared<ExactOrConversion>(std::move(f));
  if (p->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_closure_rvalue_exact_ok() {
  Closure f = closure;
  auto p = std::make_shared<ExactOrConversion>(std::move(f));
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// The conversion is still selected when it is the only viable constructor.
struct ConversionOnly {
  int tag;
  explicit ConversionOnly(std::function<void()>&&) : tag(7) {}
};

int make_shared_closure_rvalue_conversion_bad() {
  Closure f = closure;
  auto p = std::make_shared<ConversionOnly>(std::move(f));
  if (p->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

struct ConstOrTemplate {
  int tag;
  explicit ConstOrTemplate(const Argument&) : tag(0) {}
  template <typename U>
  explicit ConstOrTemplate(U&&) : tag(7) {}
};

// C++ selects the forwarding constructor template for a mutable rvalue, but
// constructor templates are not ranked: the const reference one runs.
int FP_make_shared_rvalue_forwarding_template_ok() {
  Argument a;
  auto p = std::make_shared<ConstOrTemplate>(std::move(a));
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// A volatile rvalue binds only a reference to a volatile object, whatever the
// order of declaration.
struct VolatileFirst {
  int tag;
  explicit VolatileFirst(const volatile Argument&&) : tag(7) {}
  explicit VolatileFirst(Argument&&) : tag(0) {}
};

struct VolatileLast {
  int tag;
  explicit VolatileLast(Argument&&) : tag(0) {}
  explicit VolatileLast(const volatile Argument&&) : tag(7) {}
};

int make_shared_volatile_rvalue_bad() {
  volatile Argument a;
  auto p = std::make_shared<VolatileFirst>(std::move(a));
  if (p->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_volatile_rvalue_ok() {
  volatile Argument a;
  auto p = std::make_shared<VolatileFirst>(std::move(a));
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_volatile_rvalue_declared_last_bad() {
  volatile Argument a;
  auto p = std::make_shared<VolatileLast>(std::move(a));
  if (p->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_volatile_rvalue_declared_last_ok() {
  volatile Argument a;
  auto p = std::make_shared<VolatileLast>(std::move(a));
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// A reference to a const volatile object does not bind an rvalue.
struct ConstFirst {
  int tag;
  ConstFirst(const Argument&, const int&) : tag(7) {}
  ConstFirst(const volatile Argument&, int&&) : tag(0) {}
};

struct ConstLast {
  int tag;
  ConstLast(const volatile Argument&, int&&) : tag(0) {}
  ConstLast(const Argument&, const int&) : tag(7) {}
};

int make_shared_rvalue_skips_const_volatile_reference_bad() {
  Argument a;
  int n = 0;
  auto p = std::make_shared<ConstFirst>(std::move(a), std::move(n));
  if (p->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_rvalue_skips_const_volatile_reference_ok() {
  Argument a;
  int n = 0;
  auto p = std::make_shared<ConstFirst>(std::move(a), std::move(n));
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_rvalue_skips_const_volatile_reference_last_bad() {
  Argument a;
  int n = 0;
  auto p = std::make_shared<ConstLast>(std::move(a), std::move(n));
  if (p->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_rvalue_skips_const_volatile_reference_last_ok() {
  Argument a;
  int n = 0;
  auto p = std::make_shared<ConstLast>(std::move(a), std::move(n));
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// Binding the pointer itself beats converting it to a pointer to const.
struct PointerFirst {
  int tag;
  explicit PointerFirst(long* const&) : tag(7) {}
  explicit PointerFirst(const long*&&) : tag(0) {}
};

struct PointerLast {
  int tag;
  explicit PointerLast(const long*&&) : tag(0) {}
  explicit PointerLast(long* const&) : tag(7) {}
};

int make_shared_pointer_rvalue_exact_bad() {
  long x = 0;
  long* q = &x;
  auto p = std::make_shared<PointerFirst>(std::move(q));
  if (p->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_pointer_rvalue_exact_ok() {
  long x = 0;
  long* q = &x;
  auto p = std::make_shared<PointerFirst>(std::move(q));
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_pointer_rvalue_exact_declared_last_bad() {
  long x = 0;
  long* q = &x;
  auto p = std::make_shared<PointerLast>(std::move(q));
  if (p->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_pointer_rvalue_exact_declared_last_ok() {
  long x = 0;
  long* q = &x;
  auto p = std::make_shared<PointerLast>(std::move(q));
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// The type of an int may be that of an enum, so which constructor binds an
// int better is not known: the first one declared runs.
struct IntPointerLast {
  int tag;
  explicit IntPointerLast(const int*&&) : tag(0) {}
  explicit IntPointerLast(int* const&) : tag(7) {}
};

int FP_make_shared_int_pointer_rvalue_exact_declared_last_ok() {
  int x = 0;
  int* q = &x;
  auto p = std::make_shared<IntPointerLast>(std::move(q));
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// A pointer qualification conversion keeps the cv-qualifiers of each level,
// so the constructor that would drop const is not viable, though it binds the
// other argument better.
struct KeepsConstFirst {
  int tag;
  KeepsConstFirst(const volatile long*, const long&) : tag(7) {}
  KeepsConstFirst(long*, long&&) : tag(0) {}
};

struct KeepsConstLast {
  int tag;
  KeepsConstLast(long*, long&&) : tag(0) {}
  KeepsConstLast(const volatile long*, const long&) : tag(7) {}
};

int make_shared_pointer_keeps_const_bad() {
  const long* q = nullptr;
  long n = 0;
  auto p = std::make_shared<KeepsConstFirst>(std::move(q), std::move(n));
  if (p->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_pointer_keeps_const_ok() {
  const long* q = nullptr;
  long n = 0;
  auto p = std::make_shared<KeepsConstFirst>(std::move(q), std::move(n));
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_pointer_keeps_const_declared_last_bad() {
  const long* q = nullptr;
  long n = 0;
  auto p = std::make_shared<KeepsConstLast>(std::move(q), std::move(n));
  if (p->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_pointer_keeps_const_declared_last_ok() {
  const long* q = nullptr;
  long n = 0;
  auto p = std::make_shared<KeepsConstLast>(std::move(q), std::move(n));
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// A level that gains const needs const at each level above it: long** does
// not convert to const long**.
struct ConstAboveFirst {
  int tag;
  ConstAboveFirst(const long* const*, const long&) : tag(7) {}
  ConstAboveFirst(const long**, long&&) : tag(0) {}
};

struct ConstAboveLast {
  int tag;
  ConstAboveLast(const long**, long&&) : tag(0) {}
  ConstAboveLast(const long* const*, const long&) : tag(7) {}
};

int make_shared_pointer_const_above_bad() {
  long** q = nullptr;
  long n = 0;
  auto p = std::make_shared<ConstAboveFirst>(std::move(q), std::move(n));
  if (p->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_pointer_const_above_ok() {
  long** q = nullptr;
  long n = 0;
  auto p = std::make_shared<ConstAboveFirst>(std::move(q), std::move(n));
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_pointer_const_above_declared_last_bad() {
  long** q = nullptr;
  long n = 0;
  auto p = std::make_shared<ConstAboveLast>(std::move(q), std::move(n));
  if (p->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_pointer_const_above_declared_last_ok() {
  long** q = nullptr;
  long n = 0;
  auto p = std::make_shared<ConstAboveLast>(std::move(q), std::move(n));
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// Of two qualification conversions, the one to the less qualified pointer.
struct FewerQualifiersFirst {
  int tag;
  explicit FewerQualifiersFirst(const volatile long*) : tag(0) {}
  explicit FewerQualifiersFirst(const long*) : tag(7) {}
};

struct FewerQualifiersLast {
  int tag;
  explicit FewerQualifiersLast(const long*) : tag(7) {}
  explicit FewerQualifiersLast(const volatile long*) : tag(0) {}
};

int make_shared_pointer_fewer_qualifiers_bad() {
  long* q = nullptr;
  auto p = std::make_shared<FewerQualifiersFirst>(std::move(q));
  if (p->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_pointer_fewer_qualifiers_ok() {
  long* q = nullptr;
  auto p = std::make_shared<FewerQualifiersFirst>(std::move(q));
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_pointer_fewer_qualifiers_declared_last_bad() {
  long* q = nullptr;
  auto p = std::make_shared<FewerQualifiersLast>(std::move(q));
  if (p->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_pointer_fewer_qualifiers_declared_last_ok() {
  long* q = nullptr;
  auto p = std::make_shared<FewerQualifiersLast>(std::move(q));
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// A class parameter taken by value is initialized from an object of its class
// whatever its cv-qualifiers, here by a constructor taking a volatile object;
// a reference to a const object does not bind a volatile one.
struct VolatileCopyable {
  VolatileCopyable() {}
  VolatileCopyable(volatile VolatileCopyable&) {}
};

struct TakesByValue {
  int* p;
  explicit TakesByValue(VolatileCopyable) : p(nullptr) {}
};

int make_shared_volatile_by_value_bad() {
  volatile VolatileCopyable arg;
  auto s = std::make_shared<TakesByValue>(arg);
  return *s->p;
}

struct ConstRefOrByValue {
  int tag;
  explicit ConstRefOrByValue(const VolatileCopyable&) : tag(0) {}
  explicit ConstRefOrByValue(VolatileCopyable) : tag(7) {}
};

struct ByValueOrConstRef {
  int tag;
  explicit ByValueOrConstRef(VolatileCopyable) : tag(7) {}
  explicit ByValueOrConstRef(const VolatileCopyable&) : tag(0) {}
};

int make_shared_volatile_skips_const_reference_bad() {
  volatile VolatileCopyable arg;
  auto p = std::make_shared<ConstRefOrByValue>(arg);
  if (p->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_volatile_skips_const_reference_ok() {
  volatile VolatileCopyable arg;
  auto p = std::make_shared<ConstRefOrByValue>(arg);
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_volatile_skips_const_reference_declared_last_bad() {
  volatile VolatileCopyable arg;
  auto p = std::make_shared<ByValueOrConstRef>(arg);
  if (p->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_volatile_skips_const_reference_declared_last_ok() {
  volatile VolatileCopyable arg;
  auto p = std::make_shared<ByValueOrConstRef>(arg);
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// Whether a closure converts to a std::function is not known: its signature is
// not in the type, so with two of them the first one declared runs.
struct CallableFirst {
  int tag;
  CallableFirst(std::function<int()>&&, const long&) : tag(7) {}
  CallableFirst(std::function<void(long)>&&, long&&) : tag(0) {}
};

struct CallableLast {
  int tag;
  CallableLast(std::function<void(long)>&&, long&&) : tag(0) {}
  CallableLast(std::function<int()>&&, const long&) : tag(7) {}
};

int make_shared_closure_first_declared_bad() {
  auto f = [] { return 1; };
  long n = 0;
  auto p = std::make_shared<CallableFirst>(std::move(f), std::move(n));
  if (p->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_closure_first_declared_ok() {
  auto f = [] { return 1; };
  long n = 0;
  auto p = std::make_shared<CallableFirst>(std::move(f), std::move(n));
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int FP_make_shared_closure_declared_last_ok() {
  auto f = [] { return 1; };
  long n = 0;
  auto p = std::make_shared<CallableLast>(std::move(f), std::move(n));
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// The models of std::vector::push_back and emplace_back construct an element
// that owns a pointer with the constructor selected the same way.
struct OwnerCopyFirst {
  int tag;
  int* p;
  explicit OwnerCopyFirst(int* q) : tag(1), p(q) {}
  OwnerCopyFirst(const OwnerCopyFirst& other) : tag(0), p(other.p) {}
  OwnerCopyFirst(OwnerCopyFirst&&) : tag(7), p(nullptr) {}
  explicit OwnerCopyFirst(const volatile Argument&&) : tag(7), p(nullptr) {}
  explicit OwnerCopyFirst(Argument&&) : tag(0), p(nullptr) {}
  ~OwnerCopyFirst() { p = nullptr; }
};

struct OwnerCopyLast {
  int tag;
  int* p;
  explicit OwnerCopyLast(int* q) : tag(1), p(q) {}
  explicit OwnerCopyLast(Argument&&) : tag(0), p(nullptr) {}
  explicit OwnerCopyLast(const volatile Argument&&) : tag(7), p(nullptr) {}
  OwnerCopyLast(OwnerCopyLast&&) : tag(7), p(nullptr) {}
  OwnerCopyLast(const OwnerCopyLast& other) : tag(0), p(other.p) {}
  ~OwnerCopyLast() { p = nullptr; }
};

int vector_push_back_rvalue_moves_bad() {
  int x = 0;
  std::vector<OwnerCopyFirst> v;
  OwnerCopyFirst o(&x);
  v.push_back(std::move(o));
  return *v[0].p;
}

int vector_push_back_lvalue_copies_ok() {
  int x = 0;
  std::vector<OwnerCopyFirst> v;
  OwnerCopyFirst o(&x);
  v.push_back(o);
  return *v[0].p;
}

int vector_push_back_rvalue_moves_declared_last_bad() {
  int x = 0;
  std::vector<OwnerCopyLast> v;
  OwnerCopyLast o(&x);
  v.push_back(std::move(o));
  return *v[0].p;
}

int vector_push_back_lvalue_copies_declared_last_ok() {
  int x = 0;
  std::vector<OwnerCopyLast> v;
  OwnerCopyLast o(&x);
  v.push_back(o);
  return *v[0].p;
}

int vector_emplace_back_volatile_rvalue_bad() {
  volatile Argument a;
  std::vector<OwnerCopyFirst> v;
  v.emplace_back(std::move(a));
  if (v[0].tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int vector_emplace_back_volatile_rvalue_ok() {
  volatile Argument a;
  std::vector<OwnerCopyFirst> v;
  v.emplace_back(std::move(a));
  if (v[0].tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int vector_emplace_back_volatile_rvalue_declared_last_bad() {
  volatile Argument a;
  std::vector<OwnerCopyLast> v;
  v.emplace_back(std::move(a));
  if (v[0].tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int vector_emplace_back_volatile_rvalue_declared_last_ok() {
  volatile Argument a;
  std::vector<OwnerCopyLast> v;
  v.emplace_back(std::move(a));
  if (v[0].tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// Two copy constructors: an rvalue binds only the const one, a non-const
// lvalue prefers the non-const one.
struct CopiesConstFirst {
  int tag;
  CopiesConstFirst() : tag(1) {}
  CopiesConstFirst(const CopiesConstFirst&) : tag(7) {}
  CopiesConstFirst(CopiesConstFirst&) : tag(5) {}
};

struct CopiesConstLast {
  int tag;
  CopiesConstLast() : tag(1) {}
  CopiesConstLast(CopiesConstLast&) : tag(5) {}
  CopiesConstLast(const CopiesConstLast&) : tag(7) {}
};

int make_shared_rvalue_two_copies_bad() {
  CopiesConstFirst t;
  auto p = std::make_shared<CopiesConstFirst>(std::move(t));
  if (p->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_rvalue_two_copies_ok() {
  CopiesConstFirst t;
  auto p = std::make_shared<CopiesConstFirst>(std::move(t));
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_rvalue_two_copies_declared_last_bad() {
  CopiesConstLast t;
  auto p = std::make_shared<CopiesConstLast>(std::move(t));
  if (p->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_rvalue_two_copies_declared_last_ok() {
  CopiesConstLast t;
  auto p = std::make_shared<CopiesConstLast>(std::move(t));
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_lvalue_two_copies_bad() {
  CopiesConstFirst t;
  auto p = std::make_shared<CopiesConstFirst>(t);
  if (p->tag == 5) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_lvalue_two_copies_ok() {
  CopiesConstFirst t;
  auto p = std::make_shared<CopiesConstFirst>(t);
  if (p->tag != 5) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_lvalue_two_copies_declared_last_ok() {
  CopiesConstLast t;
  auto p = std::make_shared<CopiesConstLast>(t);
  if (p->tag != 5) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// A non-const copy constructor declared before the move constructor.
struct MutableCopyFirst {
  int tag;
  MutableCopyFirst() : tag(1) {}
  MutableCopyFirst(MutableCopyFirst&) : tag(5) {}
  MutableCopyFirst(MutableCopyFirst&&) : tag(7) {}
  MutableCopyFirst(const MutableCopyFirst&) : tag(0) {}
};

struct MutableCopyLast {
  int tag;
  MutableCopyLast() : tag(1) {}
  MutableCopyLast(const MutableCopyLast&) : tag(0) {}
  MutableCopyLast(MutableCopyLast&&) : tag(7) {}
  MutableCopyLast(MutableCopyLast&) : tag(5) {}
};

int make_shared_rvalue_moves_past_mutable_copy_bad() {
  MutableCopyFirst t;
  auto p = std::make_shared<MutableCopyFirst>(std::move(t));
  if (p->tag == 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_rvalue_moves_past_mutable_copy_ok() {
  MutableCopyFirst t;
  auto p = std::make_shared<MutableCopyFirst>(std::move(t));
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

int make_shared_rvalue_moves_past_mutable_copy_declared_last_ok() {
  MutableCopyLast t;
  auto p = std::make_shared<MutableCopyLast>(std::move(t));
  if (p->tag != 7) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

} // namespace constructor_rvalue_overload
