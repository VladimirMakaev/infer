/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A local integral constant with a constant initializer is replaced by its
// value wherever a constant expression reads it, so such a read leaves nothing
// in SIL. Clang reports a local whose every reference is such a read, and its
// initializer is then not a dead store.

namespace compile_time_constants {

void consume(int);
template <int N>
void consume_tag();
template <int N>
struct Width {
  static constexpr int value = N;
};
int produce();
int opaque(int);
const int& produce_ref();
[[noreturn]] void fail();
void nonthrowing_consume(int) noexcept;
consteval int fold(int x) { return x; }
template <auto V>
void consume_auto();
template <int N>
constexpr int width_v = N;
struct Taker {
  template <int N>
  int take() {
    return N;
  }
};
// converting to this template parameter binds the constant to a reference
// that the constructor never reads
struct Ignore {
  constexpr Ignore(const int&) {}
};
template <Ignore V>
void ignore_value();
template <Ignore V>
struct IgnoreTag {};
template <Ignore V>
using IgnoreAlias = int;
template <Ignore V>
constexpr int ignore_v = 1;
struct IgnoreMember {
  template <Ignore V>
  constexpr int ignore() {
    return 1;
  }
};
constexpr bool always_true() { return true; }
constexpr bool always_false() { return false; }

void if_constexpr_condition_ok() {
  const int count = 4;
  if constexpr (count > 3) {
    consume(1);
  }
}

void case_label_ok(int x) {
  const int expected = 4;
  switch (x) {
    case expected:
      consume(1);
  }
}

void enumerator_initializer_ok() {
  const int base = 4;
  enum { Value = base + 1 };
  consume(Value);
}

void static_assert_ok() {
  const int n = 42;
  static_assert(n == 42, "n");
}

void array_bound_ok() {
  const int n = 4;
  int a[n];
  a[0] = 43;
  consume(a[0]);
}

void array_type_in_sizeof_ok() {
  const int n = 4;
  consume(sizeof(int[n]));
}

void template_argument_ok() {
  const int n = 42;
  consume_tag<n>();
}

void class_template_argument_ok() {
  const int n = 42;
  consume(Width<n>::value);
}

void auto_template_argument_ok() {
  const int n = 42;
  consume_auto<n>();
}

void variable_template_argument_ok() {
  const int n = 42;
  consume(width_v<n>);
}

void member_template_argument_ok() {
  const int n = 42;
  consume(Taker{}.take<n>());
}

// a static_assert that compiled holds, so both operands of && were evaluated
void static_assert_after_call_ok() {
  const int n = 42;
  static_assert(always_true() && n == 42, "n");
}

// the template is resolved when the lambda is defined, which converts the
// argument even though the lambda is never instantiated
void resolved_template_argument_in_generic_lambda_ok() {
  const int n = 42;
  auto lambda = []<class T> { consume_tag<n>(); };
  (void)lambda;
}

void alignment_ok() {
  const int n = 8;
  alignas(n) int aligned = 0;
  consume(aligned);
}

void bit_field_width_ok() {
  const int n = 3;
  struct Bits {
    int field : n;
  };
  Bits bits{};
  consume(bits.field);
}

void immediate_call_value_ok() {
  const int n = 42;
  consume(fold(n));
}

void immediate_call_in_if_constexpr_ok() {
  const int n = 42;
  if constexpr (fold(n) == 42) {
    consume(1);
  }
}

enum class Color { Red, Green };

void scoped_enum_case_label_ok(Color color) {
  const Color expected = Color::Green;
  switch (color) {
    case expected:
      consume(1);
  }
}

void left_of_and_in_if_constexpr_ok() {
  const int n = 42;
  if constexpr (n == 42 && sizeof(int) == 4) {
    consume(1);
  }
}

void right_of_and_in_if_constexpr_ok() {
  const int n = 42;
  if constexpr (sizeof(int) == 4 && n == 42) {
    consume(1);
  }
}

void chosen_operand_ok() {
  const int n = 42;
  if constexpr (__builtin_choose_expr(true, n == 42, false)) {
    consume(1);
  }
}

void constant_and_runtime_read_ok() {
  const int count = 4;
  if constexpr (count > 3) {
    consume(count);
  }
}

void unused_constexpr_ok() {
  constexpr int n = 42;
  consume(43);
}

// volatile stores are never reported, whatever this exemption says
void volatile_type_only_ok() {
  const volatile int n = 42;
  consume(alignof(decltype(n)));
}

void unused_constant_bad() {
  const int n = 42;
  consume(43);
}

void unused_runtime_constant_bad() {
  const int n = produce();
  consume(43);
}

// named only in a type: nothing uses the value
void type_only_bad() {
  const int n = 42;
  consume(alignof(decltype(n)));
}

void mutable_type_only_bad() {
  int n = 42;
  consume(alignof(decltype(n)));
}

void reference_type_only_bad() {
  const int& n = produce_ref();
  consume(alignof(decltype(n)));
}

// a reference that never executes is not a use in a constant expression
void read_after_return_bad() {
  const int n = 42;
  return;
  consume(n);
}

void read_after_goto_bad() {
  const int n = 42;
  goto done;
  consume(n);
done:
  consume(99);
}

void read_after_noreturn_bad() {
  const int n = 42;
  fail();
  consume(n);
}

// the lambda is a template that is never instantiated
void read_in_uninstantiated_generic_lambda_bad() {
  const int n = 42;
  [](auto) -> int { return n; };
}

void second_constant_unused_bad() {
  const int used = 4;
  const int unused = 43;
  if constexpr (used > 3) {
    consume(1);
  }
}

// sizeof, alignof, noexcept and requires do not read the value of their operand
void sizeof_in_if_constexpr_bad() {
  const int n = 42;
  if constexpr (sizeof(n) == sizeof(int)) {
    consume(1);
  }
}

void sizeof_in_case_label_bad(int x) {
  const int n = 42;
  switch (x) {
    case sizeof(n):
      consume(1);
  }
}

void sizeof_in_enumerator_bad() {
  const int n = 42;
  enum { Value = sizeof(n) };
  consume(Value);
}

void sizeof_in_static_assert_bad() {
  const int n = 42;
  static_assert(sizeof(n) == sizeof(int), "n");
}

void sizeof_in_array_bound_bad() {
  const int n = 42;
  int a[sizeof(n)];
  a[0] = 43;
  consume(a[0]);
}

void sizeof_in_template_argument_bad() {
  const int n = 42;
  consume_tag<sizeof(n)>();
}

void alignof_in_alignment_bad() {
  const int n = 42;
  alignas(alignof(decltype(n))) int aligned = 0;
  consume(aligned);
}

void noexcept_in_if_constexpr_bad() {
  const int n = 42;
  if constexpr (noexcept(nonthrowing_consume(n))) {
    consume(1);
  }
}

void simple_requirement_bad() {
  const int n = 42;
  if constexpr (requires { n + 1; }) {
    consume(1);
  }
}

void immediate_call_sizeof_bad() {
  const int n = 42;
  consume(fold(sizeof(n)));
}

// operands that are not evaluated
void short_circuited_in_if_constexpr_bad() {
  const int n = 42;
  if constexpr (true || n == 42) {
    consume(1);
  }
}

void short_circuited_and_in_if_constexpr_bad() {
  const int n = 42;
  if constexpr (sizeof(int) == 0 && n == 42) {
    consume(1);
  }
}

// the template is not known until the lambda is instantiated, which never
// happens, so the argument is never converted
void uninstantiated_dependent_call_bad() {
  const int value = 42;
  auto lambda = []<class T> { T::template apply<value>(); };
  (void)lambda;
}

void uninstantiated_dependent_type_bad() {
  const int value = 42;
  auto lambda = []<class T> {
    using Argument = typename T::template Tag<value>;
  };
  (void)lambda;
}

void unchosen_operand_in_if_constexpr_bad() {
  const int n = 42;
  if constexpr (__builtin_choose_expr(true, true, n == 42)) {
    consume(1);
  }
}

void unchosen_operand_in_case_label_bad(int x) {
  const int n = 42;
  switch (x) {
    case __builtin_choose_expr(true, 1, n + 3):
      consume(1);
  }
}

void unchosen_operand_in_enumerator_bad() {
  const int n = 42;
  enum { Value = __builtin_choose_expr(true, 1, n + 3) };
  consume(Value);
}

void unselected_conditional_arm_bad() {
  const int n = 42;
  enum { Value = true ? 1 : n };
  consume(Value);
}

void generic_selection_controlling_expression_bad() {
  const int n = 42;
  if constexpr (_Generic(n + 1, int: true, default: false)) {
    consume(1);
  }
}

void generic_selection_unselected_association_bad() {
  const int n = 42;
  if constexpr (_Generic(0, int: true, default: n + 1 == 43)) {
    consume(1);
  }
}

void classify_type_argument_bad() {
  const int n = 42;
  if constexpr (__builtin_classify_type(n + 1) == __builtin_classify_type(1)) {
    consume(1);
  }
}

void constant_p_argument_bad() {
  const int n = 42;
  if constexpr (!__builtin_constant_p(opaque(0) + n)) {
    consume(1);
  }
}

// the conversion to a class type binds the constant to a reference and never
// reads it
void ignored_constructor_function_bad() {
  const int value = 42;
  ignore_value<value>();
}

void ignored_constructor_member_bad() {
  const int value = 42;
  consume(IgnoreMember{}.ignore<value>());
}

void ignored_constructor_class_bad() {
  const int value = 42;
  IgnoreTag<value> tag;
  (void)tag;
}

void ignored_constructor_alias_bad() {
  const int value = 42;
  IgnoreAlias<value> alias = 0;
  consume(alias);
}

void ignored_constructor_variable_bad() {
  const int value = 42;
  consume(ignore_v<value>);
}

// FALSE POSITIVE: whether the right operand is evaluated depends on a call,
// which is not run again to find out
void FP_right_of_or_after_call_ok() {
  const int n = 42;
  if constexpr (always_false() || n == 42) {
    consume(1);
  }
}

// FALSE POSITIVE: the case label reads the value, but the member function of
// the local class also reads it at run time, so not every reference is a read
// by constant evaluation
void FP_read_in_local_class_member_ok(int x) {
  const int n = 42;
  struct Unused {
    int read() const { return n; }
  };
  switch (x) {
    case n:
      consume(1);
  }
}

// FALSE POSITIVE: the static_assert reads the value, but the unreachable read is
// a reference at run time, so not every reference is a read by constant
// evaluation
void FP_static_assert_and_unreachable_read_ok() {
  const int n = 42;
  static_assert(n == 42, "n");
  return;
  consume(n);
}

// Both locals of one macro expansion get the same name, so neither is exempt.
// Two reports: the unused mutable store is a real dead store, the constant read
// by the if constexpr is a FALSE POSITIVE.
#define TWO_SCOPES             \
  {                            \
    const int value = 4;       \
    if constexpr (value > 3) { \
      consume(1);              \
    }                          \
  }                            \
  {                            \
    int value = 43;            \
    consume(2);                \
  }

void same_name_in_one_expansion_bad() { TWO_SCOPES }

#undef TWO_SCOPES

// The constant in the discarded branch is never translated, and the unused
// mutable local of the same expansion is still reported.
#define DISCARDED_ENUM_AND_DEAD_STORE \
  if constexpr (false) {              \
    const int value = 4;              \
    enum { Value = value };           \
  }                                   \
  {                                   \
    int value = 43;                   \
    consume(2);                       \
  }

void discarded_constant_and_dead_store_bad() {
  const int trigger = 49;
  consume(trigger);
  DISCARDED_ENUM_AND_DEAD_STORE
}

#undef DISCARDED_ENUM_AND_DEAD_STORE

// The constant belongs to the lambda, where its only read is the enumerator, so
// the lambda reports nothing; the unused mutable local of the enclosing function
// is still reported.
#define LAMBDA_ENUM_AND_DEAD_STORE \
  [] {                             \
    const int value = 4;           \
    enum { Value = value };        \
    consume(Value);                \
  }();                             \
  {                                \
    int value = 43;                \
    consume(2);                    \
  }

void lambda_constant_and_dead_store_bad() {
  const int trigger = 49;
  consume(trigger);
  LAMBDA_ENUM_AND_DEAD_STORE
}

#undef LAMBDA_ENUM_AND_DEAD_STORE

} // namespace compile_time_constants
