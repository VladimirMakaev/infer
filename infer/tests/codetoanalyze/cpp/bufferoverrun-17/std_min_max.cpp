/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <cstddef>

int opaque_int();
unsigned char opaque_byte();

// std::max, std::min and std::clamp of temporaries give the value they select

void max_of_temporaries_ok() {
  int a[10];
  a[std::max(-1, 0)] = 0;
}

void max_of_temporaries_bad() {
  int a[10];
  a[std::max(5, 10)] = 0;
}

void min_of_temporaries_ok() {
  int a[10];
  a[std::min(20, 9)] = 0;
}

void min_of_temporaries_bad() {
  int a[10];
  a[std::min(20, 10)] = 0;
}

void clamp_of_temporaries_ok() {
  int a[10];
  a[std::clamp(opaque_int(), 0, 9)] = 0;
}

void clamp_of_temporaries_bad() {
  int a[10];
  a[std::clamp(opaque_int(), 0, 10)] = 0;
}

struct ByteRange {
  unsigned char lo;
  unsigned char hi;
};

unsigned char byte_class[256];

// The case-folded scan of a byte range: the index stays in ['A', 'Z'].
void mark_folded_byte_range(const ByteRange& range) {
  int lo = std::max<int>(range.lo, 'a') - ('a' - 'A');
  int hi = std::min<int>(range.hi, 'z') - ('a' - 'A');
  for (int c = lo; c <= hi; c++) {
    byte_class[c] = 1;
  }
}

void call_mark_folded_byte_range_ok() {
  ByteRange range{opaque_byte(), opaque_byte()};
  mark_folded_byte_range(range);
}

void mark_scaled_folded_byte_range_bad(const ByteRange& range) {
  int lo = std::max<int>(range.lo, 'a');
  int hi = std::min<int>(range.hi, 'z');
  for (int c = lo; c <= hi; c++) {
    byte_class[4 * c] = 1;
  }
}

enum { kMinTableSize = 8 };

size_t last_bucket(size_t buckets) { return buckets - 1; }

size_t shrunk_table_last_bucket_ok(size_t buckets, int shift) {
  return last_bucket(std::max<size_t>(kMinTableSize, buckets >> shift));
}

size_t shrunk_table_last_bucket_bad(size_t buckets, int shift) {
  return last_bucket(std::min<size_t>(kMinTableSize, buckets >> shift));
}

// A reference to a variable sees the writes to the variable that follow

int max_alias_late_write_bad() {
  int a[10] = {};
  int index = 0;
  const int& selected = std::max(index, index);
  index = 10;
  return a[selected];
}

int max_alias_late_write_ok() {
  int a[10] = {};
  int index = 10;
  const int& selected = std::max(index, index);
  index = 0;
  return a[selected];
}

int min_alias_late_write_bad() {
  int a[10] = {};
  int low = 0;
  int high = 1;
  const int& selected = std::min(low, high);
  low = high = 10;
  return a[selected];
}

// reported, as without the models, from the unknown value std::clamp<int> returns
int clamp_alias_late_write_bad() {
  int a[10] = {};
  int index = 5;
  int low = 0;
  int high = 9;
  const int& selected = std::clamp(index, low, high);
  index = low = high = 10;
  return a[selected];
}

// std::clamp of a variable is not modelled, and the value std::clamp<int> of the bundled libc++
// returns is unknown
void FP_clamp_of_variable_ok(int v) {
  int a[10];
  a[std::clamp(v, 0, 9)] = 0;
}

// A user-defined comparison runs

struct Ranked {
  int number;
  int* destination;
  bool operator<(const Ranked& other) const {
    *destination = 10;
    return number < other.number;
  }
};

int comparison_side_effect_bad() {
  int a[10] = {};
  int index = 0;
  Ranked x{1, &index}, y{2, &index};
  const Ranked& selected = std::max(x, y);
  return a[index] + selected.number;
}

enum class Priority : unsigned char { First = 0, Last = 10 };

// the reverse of the order of the values
bool operator<(Priority lhs, Priority rhs) {
  return static_cast<int>(lhs) > static_cast<int>(rhs);
}

int enum_min_reversed_order_bad() {
  int a[10] = {};
  return a[static_cast<int>(std::min(Priority::First, Priority::Last))];
}

// std::max selects Priority::First, and the arguments are joined
int FP_enum_max_reversed_order_ok() {
  int a[10] = {};
  return a[static_cast<int>(std::max(Priority::First, Priority::Last))];
}

// Before C++20, char8_t is not a keyword: a specialization on this enumeration is spelled as one
// on the built-in type
enum class char8_t : unsigned char { Low = 0, High = 10 };

bool operator<(char8_t lhs, char8_t rhs) {
  return static_cast<int>(lhs) > static_cast<int>(rhs);
}

int char8_t_enum_min_reversed_order_bad() {
  int a[10] = {};
  return a[static_cast<int>(std::min(char8_t::Low, char8_t::High))];
}

// std::max selects char8_t::Low and i is 0. The arguments are joined, so i is any value: an L5,
// which default filtering drops, where taking the built-in order would report a[10] as an L1
int FP_char8_t_enum_max_reversed_order_ok() {
  int a[2] = {};
  int value = static_cast<int>(std::max(char8_t::Low, char8_t::High));
  int i = 0;
  if (value == 10) {
    i = 10;
  } else if (value != 0) {
    i = opaque_int();
  }
  return a[i];
}

// the name of the specialization spells unsigned long as unsigned_long
enum class unsigned_long : unsigned long { Low = 0, High = 10 };

bool operator<(unsigned_long lhs, unsigned_long rhs) {
  return static_cast<int>(lhs) > static_cast<int>(rhs);
}

int unsigned_long_enum_min_reversed_order_bad() {
  int a[10] = {};
  return a[static_cast<int>(std::min(unsigned_long::Low, unsigned_long::High))];
}

void index_past_end_bad() { byte_class[256] = 1; }
