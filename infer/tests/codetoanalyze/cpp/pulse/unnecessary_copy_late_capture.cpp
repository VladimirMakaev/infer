/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <string>
#include <utility>
#if __cplusplus >= 201703L
#include <cstddef>
#include <cstdint>
#include <functional>
#include <optional>
#include <string_view>
#include <variant>
#endif

namespace late_capture {

std::string make_text();
void consume(std::string);
void observe(const std::string&);
void opaque_callback(void*);
void opaque_integer(int*);

void created_after_called_ok() {
  std::string text = make_text();
  consume(text);
  auto query = [&] { observe(text); };
  query();
}

void created_before_called_after_ok() {
  std::string text = make_text();
  auto query = [&] { observe(text); };
  consume(text);
  query();
}

void created_after_never_called_bad() {
  std::string text = make_text();
  consume(text);
  auto query = [&] { observe(text); };
}

void created_before_never_called_bad() {
  std::string text = make_text();
  auto query = [&] { observe(text); };
  consume(text);
}

void called_only_before_bad() {
  std::string text = make_text();
  auto query = [&] { observe(text); };
  query();
  consume(text);
}

void reference_alias_called_after_ok() {
  std::string text = make_text();
  auto query = [&] { observe(text); };
  auto& alias = query;
  consume(text);
  alias();
}

void reference_alias_called_only_before_bad() {
  std::string text = make_text();
  auto query = [&] { observe(text); };
  auto& alias = query;
  alias();
  consume(text);
}

void copied_closure_called_after_ok() {
  std::string text = make_text();
  auto query = [&] { observe(text); };
  auto copy = query;
  consume(text);
  copy();
}

void copied_closure_never_called_bad() {
  std::string text = make_text();
  auto query = [&] { observe(text); };
  auto copy = query;
  consume(text);
}

void copied_closure_called_only_before_bad() {
  std::string text = make_text();
  auto query = [&] { observe(text); };
  auto copy = query;
  copy();
  consume(text);
}

void moved_closure_called_after_ok() {
  std::string text = make_text();
  auto query = [&] { observe(text); };
  auto moved = std::move(query);
  consume(text);
  moved();
}

void moved_closure_never_called_bad() {
  std::string text = make_text();
  auto query = [&] { observe(text); };
  auto moved = std::move(query);
  consume(text);
}

void pointer_alias_called_after_ok() {
  std::string text = make_text();
  auto query = [&] { observe(text); };
  auto* pointer = &query;
  consume(text);
  (*pointer)();
}

void source_reference_alias_ok() {
  std::string text = make_text();
  std::string& alias = text;
  auto query = [&alias] { observe(alias); };
  consume(text);
  query();
}

void inline_closure_called_after_ok() {
  std::string text = make_text();
  consume(text);
  [&] { observe(text); }();
}

void unrelated_closure_called_after_bad() {
  std::string text = make_text();
  std::string other = make_text();
  auto query = [&] { observe(text); };
  auto unrelated = [&] { observe(other); };
  query();
  consume(text);
  unrelated();
}

void only_second_copy_bad() {
  std::string text = make_text();
  auto query = [&] { observe(text); };
  consume(text); // The later query requires this copy.
  query();
  consume(text); // This final use can move.
}

void opaque_after_copy_ok() {
  std::string text = make_text();
  consume(text);
  auto query = [&] { observe(text); };
  opaque_callback(&query);
}

void opaque_before_copy_ok() {
  std::string text = make_text();
  auto query = [&] { observe(text); };
  opaque_callback(&query); // May retain the callback and invoke it later.
  consume(text);
}

template <typename F>
void invoke_now(const F& query) {
  query();
}

void known_helper_called_only_before_bad() {
  std::string text = make_text();
  auto query = [&] { observe(text); };
  invoke_now(query);
  consume(text);
}

template <typename F>
void retain_in_helper(F& query) {
  opaque_callback(&query);
}

void helper_escapes_before_copy_ok() {
  std::string text = make_text();
  auto query = [&] { observe(text); };
  retain_in_helper(query);
  consume(text);
}

template <typename F>
void invoke_and_modify_integer(const F& query, int* value) {
  query();
  opaque_integer(value);
}

void unrelated_unknown_effect_bad() {
  std::string text = make_text();
  int integer = 0;
  auto query = [&] { observe(text); };
  invoke_and_modify_integer(query, &integer);
  consume(text);
}

template <typename F>
struct CallbackBox {
  F query;
};

void local_field_called_after_ok() {
  std::string text = make_text();
  auto query = [&] { observe(text); };
  CallbackBox<decltype(query)> box{query};
  consume(text);
  box.query();
}

void local_field_never_called_bad() {
  std::string text = make_text();
  auto query = [&] { observe(text); };
  CallbackBox<decltype(query)> box{query};
  consume(text);
}

#if __cplusplus >= 201402L
auto make_query(std::string& text) {
  return [&text] { observe(text); };
}

void pointer_reassigned_bad() {
  std::string text = make_text();
  std::string other = make_text();
  auto query = make_query(text);
  auto unrelated = make_query(other);
  auto* pointer = &query;
  pointer = &unrelated;
  consume(text);
  (*pointer)();
}
#endif

void last_use_bad() {
  std::string text = make_text();
  consume(text);
}

void moved_then_copied_closure_called_after_ok() {
  std::string text = make_text();
  auto query = [&] { observe(text); };
  auto moved = std::move(query);
  auto copy = moved;
  consume(text);
  copy();
}

void opaque_retained_pointee_ok() {
  std::string text = make_text();
  std::string other = make_text();
  auto* pointer = &text;
  auto query = [&pointer] { observe(*pointer); };
  opaque_callback(&query); // May save the original pointee for a later read.
  pointer = &other;
  consume(text);
}

template <typename F>
void pass_to_opaque(F query) {
  opaque_callback(&query);
}

void temporary_callback_escapes_ok() {
  std::string text = make_text();
  consume(text);
  pass_to_opaque([&] { observe(text); });
}

void discarded_closure_after_copy_bad() {
  std::string text = make_text();
  auto query = [&] { observe(text); };
  consume(text);
  (void)query;
}

void discarded_pointer_after_copy_bad() {
  std::string text = make_text();
  auto query = [&] { observe(text); };
  consume(text);
  auto* pointer = &query;
  (void)pointer;
}

void by_value_capture_called_after_bad() {
  std::string text = make_text();
  auto query = [text] { observe(text); };
  consume(text);
  query();
}

void external_store_after_copy_ok(void** destination) {
  std::string text = make_text();
  auto query = [&] { observe(text); };
  consume(text);
  *destination = &query;
}

#if __cplusplus >= 201703L
using Number = std::variant<int, double>;
static std::size_t observed_length;

// std::visit calls the visitor before it returns and keeps no copy of it, so the reference
// captures of a visitor that is shown to keep them to itself are not used after the visit.
void generic_visitor_then_last_use_bad(const Number& number) {
  std::string text = make_text();
  std::visit([&](auto) { observed_length = text.size(); }, number);
  consume(text);
}

void monomorphic_visitor_then_last_use_bad(const std::variant<int>& number) {
  std::string text = make_text();
  std::visit([&](int) { observed_length = text.size(); }, number);
  consume(text);
}

std::size_t length_of(const std::string& text) { return text.size(); }

void visitor_reading_through_helper_then_last_use_bad(const Number& number) {
  std::string text = make_text();
  std::visit([&](auto) { observed_length = length_of(text); }, number);
  consume(text);
}

void visitor_after_copy_ok(const Number& number) {
  std::string text = make_text();
  consume(text); // The visitor below reads text.
  std::visit([&](auto) { observed_length = text.size(); }, number);
}

void visitor_also_given_to_opaque_ok(const Number& number) {
  std::string text = make_text();
  auto visitor = [&](auto) { observed_length = text.size(); };
  std::visit(visitor, number);
  opaque_callback(&visitor); // May retain the visitor and invoke it later.
  consume(text);
}

// A visitor that lets the address of a capture out, or gives it to code that may keep it, keeps
// the copy needed.
void remember(const std::string*);
void remember_by_reference(const std::string&);
void remember_wrapped(std::reference_wrapper<const std::string>);
void remember_view(std::string_view);
void observe_remembered();
static const std::string* saved_text;
static std::uintptr_t saved_bits;

void visitor_returns_capture_address_ok(const Number& number) {
  std::string text = make_text();
  const std::string* alias = std::visit([&](auto) { return &text; }, number);
  consume(text);
  observe(*alias);
}

void visitor_gives_capture_address_away_ok(const Number& number) {
  std::string text = make_text();
  std::visit([&](auto) { remember(&text); }, number);
  consume(text);
  observe_remembered();
}

void visitor_returns_closure_ok(const std::variant<int>& number) {
  std::string text = make_text();
  auto later = std::visit([&](int) { return [&] { observe(text); }; }, number);
  consume(text);
  later();
}

void visitor_writes_capture_address_to_slot_ok(const Number& number,
                                               const std::string** slot) {
  std::string text = make_text();
  std::visit([&](auto) { *slot = &text; }, number);
  consume(text);
  observe(**slot);
}

void visitor_saves_capture_address_ok(const Number& number) {
  std::string text = make_text();
  std::visit([&](auto) { saved_text = &text; }, number);
  consume(text);
  observe(*saved_text);
}

void opaque_reference_escape_ok(const Number& number) {
  std::string text = make_text();
  std::visit([&](auto) { remember_by_reference(text); }, number);
  consume(text);
  observe_remembered();
}

void remember_defined(const std::string& text) { saved_text = &text; }

void defined_reference_escape_ok(const Number& number) {
  std::string text = make_text();
  std::visit([&](auto) { remember_defined(text); }, number);
  consume(text);
  observe(*saved_text);
}

void integer_local_escape_ok(const Number& number) {
  std::string text = make_text();
  std::visit(
      [&](auto) {
        std::uintptr_t bits = reinterpret_cast<std::uintptr_t>(&text);
        saved_bits = bits;
      },
      number);
  consume(text);
  observe(*reinterpret_cast<const std::string*>(saved_bits));
}

void reference_wrapper_escape_ok(const Number& number) {
  std::string text = make_text();
  std::visit([&](auto) { remember_wrapped(std::cref(text)); }, number);
  consume(text);
  observe_remembered();
}

void string_view_escape_ok(const Number& number) {
  std::string text = make_text();
  std::visit([&](auto) { remember_view(text); }, number);
  consume(text);
  observe_remembered();
}

struct Bits {
  std::uintptr_t value;
};
Bits bits_of(const std::string& text) { return Bits{reinterpret_cast<std::uintptr_t>(&text)}; }

void aggregate_integer_field_escape_ok(const Number& number) {
  std::string text = make_text();
  std::visit([&](auto) { saved_bits = bits_of(text).value; }, number);
  consume(text);
  observe(*reinterpret_cast<const std::string*>(saved_bits));
}

// A closure the visitor holds or reaches has captures of its own, which the visitor keeps to
// itself only when that closure does.
void nested_reading_closure_then_last_use_bad(const Number& number) {
  std::string text = make_text();
  auto handle = [&](auto) { observed_length = text.size(); };
  std::visit([&](auto value) { handle(value); }, number);
  consume(text);
}

void nested_closure_by_reference_escape_ok(const Number& number) {
  std::string text = make_text();
  auto handle = [&](auto) { saved_text = &text; };
  std::visit([&](auto value) { handle(value); }, number);
  consume(text);
  observe(*saved_text);
}

void nested_closure_by_value_escape_ok(const Number& number) {
  std::string text = make_text();
  auto inner = [&] { saved_text = &text; };
  std::visit([inner](auto) { inner(); }, number);
  consume(text);
  observe(*saved_text);
}

// A member of a standard owning type keeps what it is given only when that is the object it is
// called on.
std::optional<std::string> make_maybe_text();
void consume_maybe(std::optional<std::string>);
static std::optional<const std::string*> remembered_text;

void owning_receiver_visitor_then_last_use_bad(const Number& number) {
  std::optional<std::string> maybe = make_maybe_text();
  std::visit([&](auto) { observed_length = maybe->size(); }, number);
  consume_maybe(maybe);
}

void owning_member_given_capture_address_ok(const Number& number) {
  std::string text = make_text();
  std::visit([&](auto) { remembered_text.emplace(&text); }, number);
  consume(text);
  observe(**remembered_text);
}
#endif

} // namespace late_capture
