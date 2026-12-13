/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <functional>
#include <memory>
#if __cplusplus >= 201703L
#include <variant>
#endif

// A local captured by reference in a lambda visitor, then passed by value as its last use: the
// copy is unnecessary. std::visit calls the visitor before it returns, so the lambda cannot run
// after the copy -- unlike a callback handed to code that may keep it. When std::visit was an
// unknown call, the lambda looked kept and the copy went unreported.

namespace visit_capture {

void take(std::shared_ptr<int> value);
void keep_address(std::shared_ptr<int>* p);
void store(std::function<void()>&& callback);
void store_view(std::reference_wrapper<std::function<void()>> callback);

void no_closure_copy_bad() {
  auto state = std::make_shared<int>(0);
  *state = 1;
  take(state);
}

#if __cplusplus >= 201703L
// Callbacks kept by opaque callees may run when [take] runs, so these copies are needed.

void temporary_function_stored_then_copy_ok() {
  auto state = std::make_shared<int>(0);
  store(std::function<void()>([&] { *state = 1; }));
  take(state);
}

// a view of a named callback, which is still alive
void view_of_named_callback_then_copy_ok() {
  auto state = std::make_shared<int>(0);
  std::function<void()> set = [&] { *state = 1; };
  store_view(std::ref(set));
  take(state);
}

struct Alpha {};
struct Beta {};
struct Counter {
  int n;
};

// a generic lambda, instantiated once per alternative
void visit_generic_two_types_then_copy_bad(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  std::visit([&](auto&&) { *state = 1; }, choice);
  take(state);
}

void visit_generic_one_type_then_copy_bad(const std::variant<Alpha>& choice) {
  auto state = std::make_shared<int>(0);
  std::visit([&](auto&&) { *state = 1; }, choice);
  take(state);
}

void visit_plain_lambda_then_copy_bad(const std::variant<Alpha>& choice) {
  auto state = std::make_shared<int>(0);
  std::visit([&](const Alpha&) { *state = 1; }, choice);
  take(state);
}

void visit_two_variants_then_copy_bad(const std::variant<Alpha, Beta>& x,
                                      const std::variant<Alpha, Beta>& y) {
  auto state = std::make_shared<int>(0);
  std::visit([&](auto&&, auto&&) { *state = 1; }, x, y);
  take(state);
}

// no lambda: a struct visitor holding a reference
struct Setter {
  std::shared_ptr<int>& state;
  void operator()(const Alpha&) const { *state = 1; }
  void operator()(const Beta&) const { *state = 2; }
};

void visit_struct_visitor_then_copy_bad(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  std::visit(Setter{state}, choice);
  take(state);
}

int visit_then_copy_used_after_ok(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  std::visit([&](auto&&) { *state = 1; }, choice);
  take(state);
  return *state;
}

// The visitor hands the source's address to code that may keep it and read it during [take].
void visit_exports_source_address_then_copy_ok(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  std::visit([&](auto&&) { keep_address(&state); }, choice);
  take(state);
}

// No operator() takes the alternative as it is (it converts int to double): std::visit stays an
// unknown call that may keep the visitor.
void visit_converting_visitor_then_copy_ok(const std::variant<int>& choice) {
  auto state = std::make_shared<int>(0);
  std::visit([&](double) { *state = 1; }, choice);
  take(state);
}

// The visitor modifies the alternative held by the copied variant: the copy is needed.
int visit_modifies_copied_variant_ok(const std::variant<Counter>& counter) {
  auto copy = counter;
  std::visit([](Counter& c) { c.n++; }, copy);
  return std::get<Counter>(copy).n;
}

// The visitor runs: its null dereference is in the caller.
void visit_null_dereference_bad(const std::variant<Alpha, Beta>& choice) {
  int* p = nullptr;
  std::visit([&](auto&&) { *p = 1; }, choice);
}

// Only the operator() for an alternative the variant holds runs.
struct Partial {
  int* p;
  void operator()(const Alpha&) const {}
  void operator()(const Counter&) const { *p = 1; }
};

void visit_other_overload_not_called_ok(const std::variant<Alpha>& choice) {
  std::visit(Partial{nullptr}, choice);
}
#endif

} // namespace visit_capture
