/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <functional>

// `std::clamp(v, lo, hi)` returns a reference to `lo` if `v < lo`, else to `hi` if `hi < v`, else
// to `v`. Each independent input below comes from its own function: repeated calls to one
// unknown function return the same value.

int buffer_size();
int other_buffer_size();
int found_count();
int requested_count();
int first_input();
int second_input();
int third_input();
int any_value();
unsigned long any_length();

// a buffer of size 0 is null, and the count is at most the size
int count_clamped_to_size_ok() {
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

int clamp_result_within_bounds_ok() {
  int r = std::clamp(any_value(), 0, 10);
  if (r < 0 || r > 10) {
    int* p = nullptr;
    return *p;
  }
  return r;
}

int clamp_result_reaches_upper_bound_bad() {
  int r = std::clamp(second_input(), 0, 10);
  if (r == 10) {
    int* p = nullptr;
    return *p;
  }
  return r;
}

// every input can be 5: the three cases of each call must not crowd that path out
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

int clamp_known_values_ok() {
  int below = -3, inside = 4, above = 12, lo = 0, hi = 10;
  if (std::clamp(below, lo, hi) != 0 || std::clamp(inside, lo, hi) != 4 ||
      std::clamp(above, lo, hi) != 10) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int clamp_returns_reference_to_value_ok() {
  int v = 5, lo = 0, hi = 10;
  const int& r = std::clamp(v, lo, hi);
  if (&r != &v) {
    int* p = nullptr;
    return *p;
  }
  return r;
}

int selected_reference_can_be_lo_bad(int v) {
  int lo = 0;
  int hi = 10;
  if (&std::clamp(v, lo, hi) == &lo) {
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

// the value of an argument converted to the type of the call is not modelled: for an unsigned or
// floating type the result is one of the arguments, but not chosen by value
int unsigned_long_clamp_returns_an_argument_ok(unsigned long lo, unsigned long hi) {
  unsigned long v = any_length();
  const unsigned long& r = std::clamp(v, lo, hi);
  if (&r != &v && &r != &lo && &r != &hi) {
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

// each input can be below lo: the cases of each call must not crowd that path out
int three_lower_values_bad(int a, int b, int c) {
  int lo = 0, hi = 10;
  int x = std::clamp(a, lo, hi);
  int y = std::clamp(b, lo, hi);
  int z = std::clamp(c, lo, hi);
  if (a < 0 && b < 0 && c < 0 && x == 0 && y == 0 && z == 0) {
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

int changed_enum_input_between_clamps_bad() {
  Rank v = Rank::Lower, lo = Rank::Lower, hi = Rank::Upper;
  const Rank& a = std::clamp(v, lo, hi);
  Rank first = a;
  v = Rank::Upper;
  const Rank& b = std::clamp(v, lo, hi);
  if (first != b) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int comparator_clamp_returns_an_argument_ok(int v, int lo, int hi) {
  const int& r = std::clamp(v, hi, lo, std::greater<int>());
  if (&r != &v && &r != &lo && &r != &hi) {
    int* p = nullptr;
    return *p;
  }
  return r;
}

// the result can be the reference to the null value
int comparator_clamp_of_null_value_bad(int lo, int hi) {
  int* value = nullptr;
  const int& r = std::clamp(*value, hi, lo, std::greater<int>());
  return r;
}
