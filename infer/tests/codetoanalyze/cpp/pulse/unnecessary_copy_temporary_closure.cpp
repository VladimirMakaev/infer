/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#if __cplusplus >= 201703L
#include <variant>
#endif

// A local is captured by reference in a closure that reaches code which may keep the closure, and
// is then passed by value as its last use. A temporary closure is destroyed at the end of its
// full-expression, so nothing can call it after the copy and the copy is unnecessary. A named
// closure, or a temporary bound to a reference, still exists at the copy and may still be called.

namespace temporary_closure {

void opaque_callback(void*);
void take(std::shared_ptr<int> value);

template <typename F>
void retain(F&& callback) {
  opaque_callback(&callback);
}

void temporary_escape_then_copy_bad() {
  auto state = std::make_shared<int>(0);
  retain([&] { *state = 1; });
  take(state);
}

void named_escape_then_copy_ok() {
  auto state = std::make_shared<int>(0);
  auto set = [&] { *state = 1; };
  retain(set);
  take(state);
}

void bound_temporary_escape_then_copy_ok() {
  auto state = std::make_shared<int>(0);
  auto&& set = [&] { *state = 1; };
  retain(set);
  take(state);
}

int temporary_escape_then_copy_used_after_ok() {
  auto state = std::make_shared<int>(0);
  retain([&] { *state = 1; });
  take(state);
  return *state;
}

void no_closure_copy_bad() {
  auto state = std::make_shared<int>(0);
  *state = 1;
  take(state);
}

#if __cplusplus >= 201703L
struct Alpha {};
struct Beta {};

// a generic lambda that std::visit instantiates once per alternative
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

void visit_plain_then_copy_bad(const std::variant<Alpha>& choice) {
  auto state = std::make_shared<int>(0);
  std::visit([&](const Alpha&) { *state = 1; }, choice);
  take(state);
}

int visit_then_copy_used_after_ok(const std::variant<Alpha, Beta>& choice) {
  auto state = std::make_shared<int>(0);
  std::visit([&](auto&&) { *state = 1; }, choice);
  take(state);
  return *state;
}
#endif

} // namespace temporary_closure
