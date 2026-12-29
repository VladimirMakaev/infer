/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <climits>
#include <cstddef>
#include <cstdint>
#include <limits>

// the bodies of std::numeric_limits are not translated
namespace numeric_limits_constants {

int int_bounds_ok() {
  int* p = nullptr;
  if (std::numeric_limits<int>::max() != INT_MAX ||
      std::numeric_limits<int>::min() != INT_MIN ||
      std::numeric_limits<int>::lowest() != INT_MIN) {
    return *p;
  }
  return 0;
}

int unsigned_bounds_ok() {
  int* p = nullptr;
  if (std::numeric_limits<unsigned>::max() != UINT_MAX ||
      std::numeric_limits<unsigned>::min() != 0 ||
      std::numeric_limits<unsigned>::lowest() != 0) {
    return *p;
  }
  return 0;
}

int short_bounds_ok() {
  int* p = nullptr;
  if (std::numeric_limits<short>::max() != SHRT_MAX ||
      std::numeric_limits<short>::lowest() != SHRT_MIN ||
      std::numeric_limits<unsigned short>::max() != USHRT_MAX ||
      std::numeric_limits<unsigned short>::min() != 0) {
    return *p;
  }
  return 0;
}

int wide_bounds_ok() {
  int* p = nullptr;
  if (std::numeric_limits<long>::max() != LONG_MAX ||
      std::numeric_limits<long>::min() != LONG_MIN ||
      std::numeric_limits<unsigned long>::max() != ULONG_MAX ||
      std::numeric_limits<long long>::lowest() != LLONG_MIN ||
      std::numeric_limits<unsigned long long>::max() != ULLONG_MAX ||
      std::numeric_limits<std::size_t>::max() != SIZE_MAX) {
    return *p;
  }
  return 0;
}

int char_bounds_ok() {
  int* p = nullptr;
  if (std::numeric_limits<char>::max() != CHAR_MAX ||
      std::numeric_limits<char>::min() != CHAR_MIN ||
      std::numeric_limits<signed char>::lowest() != SCHAR_MIN ||
      std::numeric_limits<unsigned char>::max() != UCHAR_MAX ||
      std::numeric_limits<char8_t>::max() != UCHAR_MAX) {
    return *p;
  }
  return 0;
}

int bool_bounds_ok() {
  int* p = nullptr;
  if (std::numeric_limits<bool>::max() != true ||
      std::numeric_limits<bool>::min() != false ||
      std::numeric_limits<bool>::lowest() != false) {
    return *p;
  }
  return 0;
}

int spelling_variants_ok() {
  int* p = nullptr;
  using Limits = std::numeric_limits<std::uint16_t>;
  if ((std::numeric_limits<int>::max)() != INT_MAX ||
      std::numeric_limits<const int>::max() != INT_MAX ||
      Limits::max() != 0xFFFF) {
    return *p;
  }
  return 0;
}

template <typename T>
bool is_top(T value) {
  return value == std::numeric_limits<T>::max();
}

int template_argument_ok() {
  int* p = nullptr;
  if (!is_top<std::uint8_t>(255) || is_top<std::int8_t>(-1)) {
    return *p;
  }
  return 0;
}

int int_max_bad() {
  int* p = nullptr;
  if (std::numeric_limits<int>::max() == INT_MAX) {
    return *p;
  }
  return 0;
}

int unsigned_min_bad() {
  int* p = nullptr;
  if (std::numeric_limits<unsigned>::min() == 0) {
    return *p;
  }
  return 0;
}

int long_long_lowest_bad() {
  int* p = nullptr;
  if (std::numeric_limits<long long>::lowest() < 0) {
    return *p;
  }
  return 0;
}

int unsigned_long_long_max_bad() {
  int* p = nullptr;
  if (std::numeric_limits<unsigned long long>::max() == ULLONG_MAX) {
    return *p;
  }
  return 0;
}

int char_max_bad() {
  int* p = nullptr;
  if (std::numeric_limits<char>::max() == CHAR_MAX) {
    return *p;
  }
  return 0;
}

int bool_max_bad() {
  int* p = nullptr;
  if (std::numeric_limits<bool>::max()) {
    return *p;
  }
  return 0;
}

int template_argument_bad() {
  int* p = nullptr;
  if (is_top<std::uint8_t>(255)) {
    return *p;
  }
  return 0;
}

enum Plain { kA, kB };

enum class Scoped : unsigned char { kLow, kHigh };

enum class Specialized { kFirst, kLast };

} // namespace numeric_limits_constants

template <>
class std::numeric_limits<numeric_limits_constants::Specialized> {
 public:
  static constexpr numeric_limits_constants::Specialized max() {
    return numeric_limits_constants::Specialized::kLast;
  }
};

namespace numeric_limits_constants {

// std::numeric_limits is not specialized for an enumeration, so max() returns
// Plain{}: it stays unknown, although Plain is translated as int
int plain_enum_max_bad() {
  int* p = nullptr;
  if (std::numeric_limits<Plain>::max() == kA) {
    return *p;
  }
  return 0;
}

int scoped_enum_max_bad() {
  int* p = nullptr;
  if (std::numeric_limits<Scoped>::max() == Scoped::kLow) {
    return *p;
  }
  return 0;
}

// FP: the value of max() for an enumeration is not known
int FP_plain_enum_max_ok() {
  int* p = nullptr;
  if (std::numeric_limits<Plain>::max() != kA) {
    return *p;
  }
  return 0;
}

// the translated body of a program's own specialization is used
int specialized_enum_max_ok() {
  int* p = nullptr;
  if (std::numeric_limits<Specialized>::max() != Specialized::kLast) {
    return *p;
  }
  return 0;
}

int nullptr_t_max_bad() {
  int* p = nullptr;
  if (std::numeric_limits<std::nullptr_t>::max() == nullptr) {
    return *p;
  }
  return 0;
}

// FP: the width of wchar_t depends on the target, and its maximum is not known
int FP_wchar_max_ok() {
  int* p = nullptr;
  if (std::numeric_limits<wchar_t>::max() != WCHAR_MAX) {
    return *p;
  }
  return 0;
}

// FP: char16_t and char32_t are as wide as the target's uint_least16_t and
// uint_least32_t, not always as unsigned short and unsigned int (char32_t is
// 32 bits wide where int is 16 bits), so their maxima are not known
int FP_char16_max_ok() {
  int* p = nullptr;
  if (std::numeric_limits<char16_t>::max() != 0xFFFF) {
    return *p;
  }
  return 0;
}

int FP_char32_max_ok() {
  int* p = nullptr;
  if (std::numeric_limits<char32_t>::max() != 0xFFFFFFFF) {
    return *p;
  }
  return 0;
}

int char32_max_bad() {
  int* p = nullptr;
  if (std::numeric_limits<char32_t>::max() == 0xFFFFFFFF) {
    return *p;
  }
  return 0;
}

struct Candidate {
  int distance;
  bool preferred;
};

// the first distance is at most 100, below the max() sentinel, so `best` is
// set before the tie-break reads it
const Candidate* sentinel_tie_break_ok(const Candidate (&candidates)[2]) {
  const Candidate* best = nullptr;
  int best_distance = std::numeric_limits<int>::max();
  for (const auto& candidate : candidates) {
    const int n = candidate.distance < 100 ? candidate.distance : 100;
    if (n < best_distance || (n == best_distance && !best->preferred)) {
      best_distance = n;
      best = &candidate;
    }
  }
  return best;
}

// looking for the largest distance from a min() sentinel: a first distance
// INT_MIN ties with it and the tie-break reads the null `best`
const Candidate* sentinel_tie_break_bad(const Candidate (&candidates)[2]) {
  const Candidate* best = nullptr;
  int best_distance = std::numeric_limits<int>::min();
  for (const auto& candidate : candidates) {
    const int n = candidate.distance < 100 ? candidate.distance : 100;
    if (n > best_distance || (n == best_distance && !best->preferred)) {
      best_distance = n;
      best = &candidate;
    }
  }
  return best;
}

} // namespace numeric_limits_constants
