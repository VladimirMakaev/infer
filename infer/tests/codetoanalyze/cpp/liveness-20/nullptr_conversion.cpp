/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Converting a variable of type std::nullptr_t to a pointer gives null without
// reading the variable, but the conversion still uses it: a store whose only
// use is such a conversion is not dead.

namespace nullptr_conversion {

void consume(int);
void consume_pointer(int*);

struct NullEndRange {
  int* begin();
  decltype(nullptr) end();
};

struct PointerEndRange {
  int* begin();
  int* end();
};

struct Item {
  int field;
};

// the loop compares `__begin1` with `__end1`, which converts `__end1`
void range_for_nullptr_end_ok(NullEndRange& range) {
  for (int value : range) {
    consume(value);
  }
}

void range_for_pointer_end_ok(PointerEndRange& range) {
  for (int value : range) {
    consume(value);
  }
}

void compared_sentinel_ok(NullEndRange& range) {
  auto sentinel = range.end();
  auto pointer = range.begin();
  if (pointer != sentinel) {
    consume(*pointer);
  }
}

void converted_sentinel_ok(NullEndRange& range) {
  auto sentinel = range.end();
  int* pointer = sentinel;
  consume_pointer(pointer);
}

void sentinel_passed_as_pointer_ok(NullEndRange& range) {
  auto sentinel = range.end();
  consume_pointer(sentinel);
}

int* sentinel_returned_ok(NullEndRange& range) {
  auto sentinel = range.end();
  return sentinel;
}

void sentinel_to_member_pointer_ok(NullEndRange& range) {
  auto sentinel = range.end();
  int Item::*member = sentinel;
  if (member != nullptr) {
    consume(42);
  }
}

void parameter_overwritten_then_converted_ok(NullEndRange& range,
                                             decltype(nullptr) sentinel) {
  sentinel = range.end();
  consume_pointer(sentinel);
}

void uninitialized_sentinel_converted_ok() {
  decltype(nullptr) sentinel;
  int* pointer = sentinel;
  consume_pointer(pointer);
}

void unused_sentinel_bad(NullEndRange& range) {
  auto sentinel = range.end();
  consume(42);
}

void unused_integer_bad() {
  int unused = 42;
  consume(43);
}

// the conversion uses the first value only; the second one is never used
void sentinel_overwritten_after_conversion_bad(NullEndRange& range) {
  auto sentinel = range.end();
  int* pointer = sentinel;
  sentinel = range.end();
  consume_pointer(pointer);
}

// a conversion that comes before the store does not use the value it stores
void sentinel_stored_after_conversion_bad(NullEndRange& range,
                                          decltype(nullptr) sentinel) {
  consume_pointer(sentinel);
  sentinel = range.end();
}

#define ASSERT_UNUSED(X) ((void)sizeof(X))

// the conversion counts as a read, so the sizeof mention that follows the
// second store does not make that store live
void sizeof_after_overwrite_bad(NullEndRange& range) {
  auto sentinel = range.end();
  int* pointer = sentinel;
  sentinel = range.end();
  ASSERT_UNUSED(sentinel);
  consume_pointer(pointer);
}

// a conversion whose result nothing uses does not use the variable either
void discarded_conversion_bad(NullEndRange& range) {
  auto sentinel = range.end();
  static_cast<int*>(sentinel);
}

void discarded_by_comma_bad(NullEndRange& range) {
  auto sentinel = range.end();
  consume_pointer((static_cast<int*>(sentinel), static_cast<int*>(nullptr)));
}

// FALSE POSITIVES: a use is recorded only for a conversion that is directly the
// argument of a call, the initializer of a variable, the returned value or an
// operand of a comparison in an if or loop condition; these values reach the
// consumer through a comma, a cast to void or a conditional
void FP_used_through_comma_ok(NullEndRange& range) {
  auto sentinel = range.end();
  consume_pointer((consume(1), static_cast<int*>(sentinel)));
}

void FP_cast_to_void_ok(NullEndRange& range) {
  auto sentinel = range.end();
  (void)static_cast<int*>(sentinel);
}

void discarded_in_conditional_bad(NullEndRange& range, bool flag) {
  auto sentinel = range.end();
  flag ? static_cast<int*>(sentinel) : nullptr;
}

void FP_used_through_conditional_ok(NullEndRange& range, bool flag) {
  auto sentinel = range.end();
  consume_pointer(flag ? static_cast<int*>(sentinel) : nullptr);
}

void discarded_with_attribute_bad(NullEndRange& range) {
  auto sentinel = range.end();
  [[likely]] static_cast<int*>(sentinel);
}

void discarded_comparison_bad(NullEndRange& range) {
  auto sentinel = range.end();
  static_cast<int*>(sentinel) == nullptr;
}

void discarded_member_pointer_comparison_bad(NullEndRange& range) {
  auto sentinel = range.end();
  static_cast<int Item::*>(sentinel) == nullptr;
}

void compared_in_condition_ok(NullEndRange& range) {
  auto sentinel = range.end();
  if (static_cast<int*>(sentinel) == nullptr) {
    consume(42);
  }
}

int* FP_returned_after_call_ok(NullEndRange& range) {
  auto sentinel = range.end();
  return (consume(1), static_cast<int*>(sentinel));
}

void FP_used_through_statement_expression_ok(NullEndRange& range) {
  auto sentinel = range.end();
  consume_pointer(({ static_cast<int*>(sentinel); }));
}

int* effect();

void discarded_comparison_with_call_bad(NullEndRange& range) {
  auto sentinel = range.end();
  static_cast<int*>(sentinel) == effect();
}

void discarded_reversed_comparison_with_call_bad(NullEndRange& range) {
  auto sentinel = range.end();
  effect() == static_cast<int*>(sentinel);
}

void discarded_gnu_conditional_bad(NullEndRange& range, int* pointer) {
  auto sentinel = range.end();
  pointer ?: static_cast<int*>(sentinel);
}

void discarded_and_with_call_bad(NullEndRange& range, bool flag) {
  auto sentinel = range.end();
  flag && (effect() == static_cast<int*>(sentinel));
}

// the conversion is evaluated before the second assignment, whose value is never used
int* gnu_conditional_return_then_assigned_bad(NullEndRange& range) {
  auto sentinel = range.end();
  return static_cast<int*>(sentinel) ?: (sentinel = range.end(), effect());
}

struct Pair {
  int* pointer;
  int number;
};

Pair aggregate_return_then_assigned_bad(NullEndRange& range, bool flag) {
  auto sentinel = range.end();
  return {static_cast<int*>(sentinel), flag ? (sentinel = range.end(), 1) : 0};
}

// the condition uses the first value; the value stored in the branch is never used
void compared_in_and_condition_then_assigned_bad(NullEndRange& range, bool flag) {
  auto sentinel = range.end();
  if (flag && (static_cast<int*>(sentinel) == nullptr)) {
    sentinel = range.end();
  }
}

} // namespace nullptr_conversion
