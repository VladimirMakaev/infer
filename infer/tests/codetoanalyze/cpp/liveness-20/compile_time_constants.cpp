/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A local integral constant with a constant initializer is replaced by its
// value wherever a constant expression needs it, so these uses leave nothing
// in SIL. Its initializer is not a dead store when every reference to it is
// such a use.

namespace compile_time_constants {

void consume(int);
template <int N>
void consume_tag();
int produce();
const int& produce_ref();
[[noreturn]] void fail();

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

// FALSE POSITIVES: the AST does not export the expression of a static_assert,
// an array bound or a template argument, so these uses are not seen
void FP_static_assert_ok() {
  const int n = 42;
  static_assert(n == 42, "n");
}

void FP_array_bound_ok() {
  const int n = 4;
  int a[n];
  a[0] = 43;
  consume(a[0]);
}

void FP_template_argument_ok() {
  const int n = 42;
  consume_tag<n>();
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

// a reference that never executes is still not a use in a constant expression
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

void nonthrowing_consume(int) noexcept;
consteval int fold(int x) { return x; }

void left_of_and_in_if_constexpr_ok() {
  const int n = 42;
  if constexpr (n == 42 && sizeof(int) == 4) {
    consume(1);
  }
}

// sizeof, alignof, noexcept and typeid do not read the value of their operand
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

void noexcept_in_if_constexpr_bad() {
  const int n = 42;
  if constexpr (noexcept(nonthrowing_consume(n))) {
    consume(1);
  }
}

// the right operand of || is never evaluated here
void short_circuited_in_if_constexpr_bad() {
  const int n = 42;
  if constexpr (true || n == 42) {
    consume(1);
  }
}

// the member function of a local class reads the variable, but is never called
void read_in_local_class_member_bad(int x) {
  const int n = 42;
  struct Unused {
    int read() const { return n; }
  };
  switch (x) {
    case n:
      consume(1);
  }
}

// a consteval call is not one of the three constant expressions considered
void immediate_call_sizeof_bad() {
  const int n = 42;
  consume(fold(sizeof(n)));
}

// FALSE POSITIVE: a consteval call reads the value, but it is outside the
// three constant expressions considered
void FP_immediate_call_value_ok() {
  const int n = 42;
  consume(fold(n));
}

// both locals of one macro expansion get the same name, so neither is exempt:
// the unused mutable one is still reported
#define TWO_SCOPES          \
  {                         \
    const int value = 4;    \
    if constexpr (value > 3) { \
      consume(1);           \
    }                       \
  }                         \
  {                         \
    int value = 43;         \
    consume(2);             \
  }

void same_name_in_one_expansion_bad() { TWO_SCOPES }

#undef TWO_SCOPES

} // namespace compile_time_constants
