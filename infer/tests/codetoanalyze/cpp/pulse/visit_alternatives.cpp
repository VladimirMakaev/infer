/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <cstring>
#include <memory>
#include <type_traits>
#if __cplusplus >= 201703L
#include <variant>
#endif

// std::visit calls the operator() of the visitor that takes the alternative the variant holds.
// These pin how that call is made: which operator() runs, what its parameter is bound to, and
// that later tests of the held alternative agree with the visit.

namespace visit_alternatives {

#if __cplusplus >= 201703L
struct Base {
  virtual ~Base();
  int x;
};
struct A : Base {};
struct B : Base {};

using Pointers = std::variant<A*, B*>;
using Number = std::variant<int, float>;
Pointers make_pointers();
Number make_number();
void take(std::shared_ptr<int> value);
void keep_address(std::shared_ptr<int>* p);

// A pointer alternative taken by value is the pointer the variant holds, not the variant.

Base* return_pointer_alternative_ok() {
  Pointers v = make_pointers();
  return std::visit([](auto* p) -> Base* { return p; }, v);
}

size_t delete_pointer_alternative_then_index_ok() {
  Pointers v = make_pointers();
  std::visit([](auto* p) { delete p; }, v);
  return v.index();
}

struct Owner {
  Pointers owned;
  ~Owner() {
    std::visit([](auto* p) { delete p; }, owned);
  }
};

void null_pointer_alternative_bad() {
  Pointers v = make_pointers();
  bool nonnull = std::visit([](auto* p) { return p != nullptr; }, v);
  if (!nonnull) {
    int* q = nullptr;
    *q = 1;
  }
}

// Overload resolution picks one operator(); where several could take the alternative, the call
// stays unknown rather than running all of them.

struct MutableAndConst {
  int* p;
  void operator()(int&) const {}
  void operator()(const int&) const { *p = 1; }
};

void mutable_overload_only_ok(std::variant<int>& v) { std::visit(MutableAndConst{nullptr}, v); }

struct RefQualified {
  int* p;
  void operator()(const int&) const& {}
  void operator()(const int&) && { *p = 1; }
};

void lvalue_ref_qualified_overload_only_ok(const std::variant<int>& v) {
  RefQualified visitor{nullptr};
  std::visit(visitor, v);
}

struct BaseVisitor {
  int* p;
  void operator()(const int&) const { *p = 1; }
};
struct DerivedVisitor : BaseVisitor {
  void operator()(const int&) const {}
};

void hidden_base_operator_not_called_ok(const std::variant<int>& v) {
  std::visit(DerivedVisitor{{nullptr}}, v);
}

struct ReferenceAndPointer {
  int* p;
  void operator()(const A&) const {}
  void operator()(A*) const { *p = 1; }
};

void pointer_overload_not_called_ok(const std::variant<A>& v) {
  std::visit(ReferenceAndPointer{nullptr}, v);
}

// Where the call stays unknown, a visitor taken by const reference may still be kept and run.

void const_converting_visitor_exports_address_ok(const std::variant<int>& choice) {
  auto state = std::make_shared<int>(0);
  const auto visitor = [&](double) { keep_address(&state); };
  std::visit(visitor, choice);
  take(state);
}

using Five = std::variant<int, long, char, short, float>;

void const_visitor_over_many_combinations_ok(const Five& x, const Five& y) {
  auto state = std::make_shared<int>(0);
  const auto visitor = [&](auto, auto) { keep_address(&state); };
  std::visit(visitor, x, y);
  take(state);
}

// After the visit, tests of the held alternative agree with the operator() that ran.

struct SetIfInt {
  int*& p;
  int& x;
  void operator()(int&) const { p = &x; }
  void operator()(float&) const {}
};

int holds_alternative_after_visit_ok() {
  int x = 0;
  int* p = nullptr;
  auto v = make_number();
  std::visit(SetIfInt{p, x}, v);
  if (std::holds_alternative<int>(v)) {
    return *p;
  }
  return 0;
}

int index_after_visit_ok() {
  int x = 0;
  int* p = nullptr;
  auto v = make_number();
  std::visit(
      [&](auto& alternative) {
        if constexpr (std::is_same_v<std::decay_t<decltype(alternative)>, int>) {
          p = &x;
        }
      },
      v);
  if (v.index() == 0) {
    return *p;
  }
  return 0;
}

int get_if_after_visit_ok() {
  int x = 0;
  int* p = nullptr;
  auto v = make_number();
  std::visit(SetIfInt{p, x}, v);
  if (std::get_if<int>(&v) != nullptr) {
    return *p;
  }
  return 0;
}

int get_if_index_after_visit_ok() {
  int x = 0;
  int* p = nullptr;
  auto v = make_number();
  std::visit(SetIfInt{p, x}, v);
  if (std::get_if<0>(&v) != nullptr) {
    return *p;
  }
  return 0;
}

// a variant that is not visited: get_if is an unknown call
int unvisited_unchecked_get_if_ok() {
  auto v = make_number();
  return *std::get_if<int>(&v);
}

struct ExitUnlessInt {
  void operator()(int&) const {}
  void operator()(float&) const { std::abort(); }
};

int test_after_visit_without_write_ok() {
  auto v = make_number();
  std::visit(ExitUnlessInt{}, v);
  if (std::holds_alternative<float>(v)) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// a write after the visit: the variant may hold any alternative again
int test_after_visit_and_write_bad() {
  auto v = make_number();
  std::visit(ExitUnlessInt{}, v);
  v = 1.5f;
  if (std::holds_alternative<float>(v)) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// Wholesale writes of the bytes forget the alternative too.

int visit_then_memcpy_bad(const Number& w) {
  auto v = make_number();
  std::visit(ExitUnlessInt{}, v);
  std::memcpy(&v, &w, sizeof v);
  if (std::holds_alternative<float>(v)) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

struct Box {
  Number v;
  int k;
};
Box make_box();

int visit_then_memset_bad() {
  Box b = make_box();
  std::visit(ExitUnlessInt{}, b.v);
  std::memset(&b, 0, sizeof b);
  if (std::holds_alternative<float>(b.v)) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// A callee that writes the variant and then visits it: what the caller knew before does not
// constrain the callee.

struct ExitUnlessFloat {
  void operator()(int&) const { std::abort(); }
  void operator()(float&) const {}
};
void mutate(Number& v);

void mutate_then_require_float(Number& v) {
  mutate(v);
  std::visit(ExitUnlessFloat{}, v);
}

int callee_writes_then_visits_bad() {
  auto v = make_number();
  std::visit(ExitUnlessInt{}, v);
  mutate_then_require_float(v);
  int* q = nullptr;
  return *q;
}

void assign_then_require_float(Number& v) {
  v = 1.5f;
  std::visit(ExitUnlessFloat{}, v);
}

int callee_assigns_then_visits_bad() {
  auto v = make_number();
  std::visit(ExitUnlessInt{}, v);
  assign_then_require_float(v);
  int* q = nullptr;
  return *q;
}

void require_float(Number& v) { std::visit(ExitUnlessFloat{}, v); }

// the write is in the intermediate callee, the visit in the next one
void mutate_then_call_require_float(Number& v) {
  mutate(v);
  require_float(v);
}

int write_then_visit_two_callees_down_bad() {
  auto v = make_number();
  std::visit(ExitUnlessInt{}, v);
  mutate_then_call_require_float(v);
  int* q = nullptr;
  return *q;
}

struct Idle {};
struct Running {
  int* job;
};
using State = std::variant<Idle, Running>;

struct OnlyIdle {
  void operator()(const Idle&) const {}
  void operator()(const Running&) const { std::abort(); }
};
struct OnEnter {
  void operator()(const Idle&) const { std::abort(); }
  void operator()(const Running&) const {}
};

struct Machine {
  State state;
  void start(int* job) {
    state = Running{job};
    std::visit(OnEnter{}, state);
  }
  // handle the current state, then transition and run the entry action
  void tick_leak_bad(int* job) {
    std::visit(OnlyIdle{}, state);
    start(job);
    int* p = new int(1);
    (void)p;
  }
};

// The alternative known before a visit prunes the visit's outcomes. SetIfFloat sets [p] only
// for float, which the variant holds in each of these.

struct SetIfFloat {
  int*& p;
  int& x;
  void operator()(const int&) const {}
  void operator()(const float&) const { p = &x; }
};

int assign_then_visit_ok() {
  auto v = make_number();
  v = 1.5f;
  int x = 0;
  int* p = nullptr;
  std::visit(SetIfFloat{p, x}, v);
  return *p;
}

int construct_then_visit_ok() {
  Number v = 1.5f;
  int x = 0;
  int* p = nullptr;
  std::visit(SetIfFloat{p, x}, v);
  return *p;
}

int holds_alternative_then_visit_ok() {
  auto v = make_number();
  if (!std::holds_alternative<float>(v)) {
    return 0;
  }
  int x = 0;
  int* p = nullptr;
  std::visit(SetIfFloat{p, x}, v);
  return *p;
}

int index_then_visit_ok() {
  auto v = make_number();
  if (v.index() != 1) {
    return 0;
  }
  int x = 0;
  int* p = nullptr;
  std::visit(SetIfFloat{p, x}, v);
  return *p;
}

// get_if is not tied to the alternative where it is not known: the visit stays unknown
int get_if_then_visit_ok() {
  auto v = make_number();
  if (std::get_if<int>(&v) != nullptr) {
    return 0;
  }
  int x = 0;
  int* p = nullptr;
  std::visit(SetIfFloat{p, x}, v);
  return *p;
}

void reset_and_point(Number& v, int*& p, int& x) {
  v = 1.5f;
  std::visit(SetIfFloat{p, x}, v);
}

int callee_assigns_and_visits_ok() {
  auto v = make_number();
  int x = 0;
  int* p = nullptr;
  reset_and_point(v, p, x);
  return *p;
}

void point_if_float(const Number& v, int*& p, int& x) { std::visit(SetIfFloat{p, x}, v); }

int caller_knows_callee_visits_ok() {
  Number v = 1.5f;
  int x = 0;
  int* p = nullptr;
  point_if_float(v, p, x);
  return *p;
}

using Shape = std::variant<std::monostate, A, B>;
Shape make_shape();

struct PickBase {
  Base*& out;
  void operator()(std::monostate) const {}
  void operator()(A& a) const { out = &a; }
  void operator()(B& b) const { out = &b; }
};

int empty_state_checked_then_visit_ok() {
  Shape s = make_shape();
  if (std::holds_alternative<std::monostate>(s)) {
    return 0;
  }
  Base* b = nullptr;
  std::visit(PickBase{b}, s);
  return b->x;
}

// without the test, the empty alternative leaves [p] null
int unknown_then_visit_bad() {
  auto v = make_number();
  int x = 0;
  int* p = nullptr;
  std::visit(SetIfFloat{p, x}, v);
  return *p;
}
#endif

} // namespace visit_alternatives
