/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <functional>

// `std::clamp(v, lo, hi)` returns a reference to `lo` if `v < lo`, else to `hi` if `hi < v`, else
// to `v`. Without its definition, a call to std::clamp<int>, <long> or <long long> whose result is
// read by value at once is known to give at most `hi` when `hi` is an integer literal, and at most
// the larger of `v` and `lo` when both are. Every other call is unknown. Each independent input
// below comes from its own function: repeated calls to one unknown function return the same value.

int buffer_size();
int other_buffer_size();
int found_count();
int requested_count();
int first_input();
int second_input();
int third_input();
int any_value();
int some_value();
long long any_long_long();
unsigned any_unsigned();

int clamp_result_at_most_upper_bound_ok() {
  int r = std::clamp(any_value(), 0, 10);
  if (r > 10) {
    int* p = nullptr;
    return *p;
  }
  return r;
}

long long long_long_result_at_most_upper_bound_ok() {
  long long r = (std::clamp(any_long_long(), 0LL, 10LL));
  if (r > 10) {
    int* p = nullptr;
    return *p;
  }
  return r;
}

// with literal v and lo, the result is at most the larger of them, whatever the capacity
int none_found_count_ok(int capacity) {
  int* data = nullptr;
  int count = std::clamp(-1, 0, capacity);
  int sum = 0;
  for (int i = 0; i < count; i++) {
    sum += data[i];
  }
  return sum;
}

// TRUE POSITIVE: the count can be 1
int one_found_count_bad(int capacity) {
  int* data = nullptr;
  int count = std::clamp(1, 0, capacity);
  int sum = 0;
  for (int i = 0; i < count; i++) {
    sum += data[i];
  }
  return sum;
}

// TRUE POSITIVE: the count can be 1 when the buffer is null
int count_clamped_above_size_bad() {
  int size = other_buffer_size();
  if (size < 0 || size > 1000) {
    return 0;
  }
  int* data = size > 0 ? new int[size]() : nullptr;
  int count = std::clamp(requested_count(), 0, size + 1);
  int sum = 0;
  for (int i = 0; i < count; i++) {
    sum += data[i];
  }
  delete[] data;
  return sum;
}

int clamp_result_reaches_upper_bound_bad() {
  int r = std::clamp(second_input(), 0, 10);
  if (r == 10) {
    int* p = nullptr;
    return *p;
  }
  return r;
}

// Only literals bound the result. Pulse can keep the value an operand had before a conversion or
// a store into a bit-field (engine task: TBD): a signed 3-bit bit-field stores -7 as 1, and Pulse
// keeps -7. Each call below returns 1.

struct Bits {
  int n : 3;
};

int truncated_input_bad() {
  Bits b{};
  int n = -7;
  b.n = n;
  if (std::clamp(static_cast<int>(b.n), 0, 10) == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int truncated_lower_bound_bad() {
  Bits b{};
  int n = -7;
  b.n = n;
  if (std::clamp(0, static_cast<int>(b.n), 10) == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int truncated_upper_bound_bad() {
  Bits b{};
  int n = -7;
  b.n = n;
  if (std::clamp(5, 0, static_cast<int>(b.n)) == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// this call returns 0, `lo`
int truncated_upper_bound_below_lower_bound_bad() {
  Bits b{};
  int n = -7;
  b.n = n;
  if (std::clamp(-10, 0, static_cast<int>(b.n)) == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// a literal under a conversion is no literal: `(int)(bool)-1` is 1
int converted_literal_upper_bound_bad() {
  if (std::clamp(some_value(), 0, (int)(bool)-1) == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// The same values through a clamp written in the program: Pulse analyses its body on the values
// it keeps (engine task: TBD).

template <class T>
const T& written_clamp(const T& v, const T& lo, const T& hi) {
  const T& at_least_lo = v < lo ? lo : v;
  return hi < at_least_lo ? hi : at_least_lo;
}

int FN_truncated_input_written_clamp_bad() {
  Bits b{};
  int n = -7;
  b.n = n;
  if (written_clamp(static_cast<int>(b.n), 0, 10) == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int FN_truncated_lower_bound_written_clamp_bad() {
  Bits b{};
  int n = -7;
  b.n = n;
  if (written_clamp(0, static_cast<int>(b.n), 10) == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int FN_truncated_upper_bound_written_clamp_bad() {
  Bits b{};
  int n = -7;
  b.n = n;
  if (written_clamp(5, 0, static_cast<int>(b.n)) == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int FN_truncated_upper_bound_below_lower_bound_written_clamp_bad() {
  Bits b{};
  int n = -7;
  b.n = n;
  if (written_clamp(-10, 0, static_cast<int>(b.n)) == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// a bound that is no literal bounds nothing (engine task: TBD): a buffer of size 0 is null, and
// the count is at most the size
int FP_count_clamped_to_size_ok() {
  int size = buffer_size();
  if (size < 0 || size > 1000) {
    return 0;
  }
  int* data = size > 0 ? new int[size]() : nullptr;
  int count = std::clamp(found_count() + 1, 0, size);
  int sum = 0;
  for (int i = 0; i < count; i++) {
    sum += data[i];
  }
  delete[] data;
  return sum;
}

// `v` is no literal (engine task: TBD): the count is 0
int FP_none_found_index_count_ok(int capacity) {
  int last = -1;
  int* data = nullptr;
  int count = std::clamp(last + 1, 0, capacity);
  int sum = 0;
  for (int i = 0; i < count; i++) {
    sum += data[i];
  }
  return sum;
}

// the unsigned instance is not modelled
unsigned FP_unsigned_result_at_most_upper_bound_ok() {
  unsigned r = std::clamp(any_unsigned(), 0u, 10u);
  if (r > 10) {
    int* p = nullptr;
    return *p;
  }
  return r;
}

// the result is not read at once: its address could be observed, the call is unknown
int FP_result_bound_to_reference_ok() {
  const int& r = std::clamp(third_input(), 0, 10);
  if (r > 10) {
    int* p = nullptr;
    return *p;
  }
  return r;
}

// only the upper bound is known
int FP_clamp_result_at_least_lower_bound_ok() {
  int r = std::clamp(first_input(), 0, 10);
  if (r < 0) {
    int* p = nullptr;
    return *p;
  }
  return r;
}

int in_range_value_bad(int v) {
  int lo = 0, hi = 10;
  if (std::clamp(v, lo, hi) == 5) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the bound on the result assumes nothing about the parameters
int null_after_clamp_to_parameter_bad(int v) {
  int n = std::clamp(v, 0, 10);
  int* p = nullptr;
  return *p + n;
}

int three_clamps_bad() {
  const int x = std::clamp(first_input(), 0, 10);
  const int y = std::clamp(second_input(), 0, 10);
  const int z = std::clamp(third_input(), 0, 10);
  if (x == 5 && y == 5 && z == 5) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int three_upper_values_bad(int a, int b, int c) {
  int x = std::clamp(a, 0, 10);
  int y = std::clamp(b, 0, 10);
  int z = std::clamp(c, 0, 10);
  if (a > 10 && b > 10 && c > 10 && x == 10 && y == 10 && z == 10) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int three_lower_values_bad(int a, int b, int c) {
  int x = std::clamp(a, 0, 10);
  int y = std::clamp(b, 0, 10);
  int z = std::clamp(c, 0, 10);
  if (a < 0 && b < 0 && c < 0 && x == 0 && y == 0 && z == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int repeated_clamp_value_ok(int v) {
  int lo = 0;
  int hi = 10;
  int a = std::clamp(v, lo, hi);
  int b = std::clamp(v, lo, hi);
  if (a != b) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the second call sees the new value
int changed_input_between_clamps_bad() {
  int v = -5, lo = 0, hi = 10;
  int a = std::clamp(v, lo, hi);
  v = 20;
  int b = std::clamp(v, lo, hi);
  if (a == 0 && b == 10) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int deref_before_clamp(const int* p, int lo, int hi) {
  const int v = *p;
  return std::clamp(v, lo, hi);
}

int deref_before_ordered_clamp_bad() { return deref_before_clamp(nullptr, 0, 10); }

// the dereference happens before the call with reversed bounds can be reached
int deref_before_reversed_clamp_bad() { return deref_before_clamp(nullptr, 10, 0); }

// the call reads its arguments
int clamp_of_null_value_bad() {
  int* value = nullptr;
  return std::clamp(*value, 0, 10);
}

int clamp_of_deleted_value_bad() {
  int* value = new int(5);
  delete value;
  return std::clamp(*value, 0, 10);
}

// the address of the result is used: the call is unknown, so the result can be any of the
// arguments

int selected_reference_can_be_lo_bad(int v) {
  int lo = 0;
  int hi = 10;
  if (&std::clamp(v, lo, hi) == &lo) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int three_lower_references_bad(int a, int b, int c) {
  int lo = 0, hi = 10;
  const int& x = std::clamp(a, lo, hi);
  const int& y = std::clamp(b, lo, hi);
  const int& z = std::clamp(c, lo, hi);
  if (&x == &lo && &y == &lo && &z == &lo) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int three_upper_references_bad(int a, int b, int c, int lo, int hi) {
  const int& x = std::clamp(a, lo, hi);
  const int& y = std::clamp(b, lo, hi);
  const int& z = std::clamp(c, lo, hi);
  if (&x == &hi && &y == &hi && &z == &hi) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// a long long in [4294967297, 4294967299] is an int in [1, 3]
int long_long_narrowed_to_int_reference_bad(long long wide) {
  if (wide < 4294967297LL || wide > 4294967299LL) {
    return 0;
  }
  int v = wide, lo = 0, hi = 10;
  if (&std::clamp(v, lo, hi) == &v) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int write_through_result_after_narrowing_ok(long long wide) {
  if (wide < 4294967297LL || wide > 4294967299LL) {
    return 0;
  }
  int v = wide, lo = 0, hi = 10;
  const_cast<int&>(std::clamp(v, lo, hi)) = 1;
  if (hi == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// a negative int converted to unsigned short is above 10
int negative_int_converted_to_unsigned_short_bad(int input) {
  if (input >= 0 || input < -10) {
    return 0;
  }
  unsigned short v = input, lo = 0, hi = 10;
  if (&std::clamp(v, lo, hi) == &hi) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// 16777217 converted to float is 16777216, equal to hi, so the result is v
int int_rounded_to_float_bad() {
  int input = 16777217;
  float v = input, lo = 0, hi = 16777216;
  if (&std::clamp(v, lo, hi) == &v) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct Bounds {
  int v;
  int lo;
  int hi;
};

// writes through the referents reach the result
int selected_field_after_writes_bad(int v) {
  Bounds b{v, 0, 10};
  const int* r = &std::clamp(b.v, b.lo, b.hi);
  b.v = b.lo = b.hi = 42;
  if (*r == 42) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

enum class Rank { Lower = 0, Input = 1, Upper = 2 };

// not the order of the underlying values
bool operator<(Rank a, Rank b) {
  auto rank = [](Rank x) { return x == Rank::Input ? -1 : static_cast<int>(x); };
  return rank(a) < rank(b);
}

int enum_with_own_order_bad() {
  if (std::clamp(Rank::Input, Rank::Lower, Rank::Upper) == Rank::Lower) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int repeated_enum_clamp_value_ok(Rank r) {
  Rank lo = Rank::Lower;
  Rank hi = Rank::Upper;
  Rank a = std::clamp(r, lo, hi);
  Rank b = std::clamp(r, lo, hi);
  if (a != b) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct Item {
  int key;
  int* ptr;
};

bool operator<(const Item& a, const Item& b) { return a.key < b.key; }

int class_clamp_selects_valid_item_ok() {
  int n = 1;
  Item v{1, &n}, lo{0, nullptr}, hi{2, &n};
  return *std::clamp(v, lo, hi).ptr;
}

int comparator_clamp_selects_valid_item_ok() {
  int n = 1;
  Item v{1, &n}, lo{0, nullptr}, hi{2, &n};
  auto by_key = [](const Item& a, const Item& b) { return a.key < b.key; };
  return *std::clamp(v, lo, hi, by_key).ptr;
}
