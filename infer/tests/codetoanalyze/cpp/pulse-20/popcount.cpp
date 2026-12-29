/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <bit>
#include <climits>
#include <cstdint>
#include <limits>

namespace popcount {

struct Candidate {
  std::uint32_t properties;
};

// the first count is below the sentinel, so `best` is set before the
// tie-break reads it
const Candidate* sentinel_tie_break_ok(const Candidate (&passes)[2],
                                       std::uint32_t request) {
  const Candidate* best = nullptr;
  int best_distance = INT_MAX;
  for (const auto& pass : passes) {
    const int n = std::popcount(pass.properties ^ request);
    if (n < best_distance || (n == best_distance && (best->properties & 1) &&
                              !(pass.properties & 1))) {
      best_distance = n;
      best = &pass;
    }
  }
  return best;
}

// FP: `std::numeric_limits<int>::max()` calls a library function whose body is
// not translated, so the sentinel is not known to be INT_MAX
const Candidate* FP_numeric_limits_sentinel_tie_break_ok(
    const Candidate (&passes)[2], std::uint32_t request) {
  const Candidate* best = nullptr;
  int best_distance = std::numeric_limits<int>::max();
  for (const auto& pass : passes) {
    const int n = std::popcount(pass.properties ^ request);
    if (n < best_distance || (n == best_distance && (best->properties & 1) &&
                              !(pass.properties & 1))) {
      best_distance = n;
      best = &pass;
    }
  }
  return best;
}

// a first candidate with no bit set ties with the initial score 0
const Candidate* zero_sentinel_tie_break_bad(const Candidate (&passes)[2],
                                             std::uint32_t request) {
  const Candidate* best = nullptr;
  int best_distance = 0;
  for (const auto& pass : passes) {
    const int n = std::popcount(pass.properties ^ request);
    if (n < best_distance || (n == best_distance && (best->properties & 1) &&
                              !(pass.properties & 1))) {
      best_distance = n;
      best = &pass;
    }
  }
  return best;
}

int null_deref_after_popcount_bad(std::uint32_t x) {
  int* p = nullptr;
  return std::popcount(x) + *p;
}

int std_popcount_16_bad(std::uint16_t x) {
  int* p = nullptr;
  if (std::popcount(x) == 16) {
    return *p;
  }
  return 0;
}

int std_popcount_above_16_ok(std::uint16_t x) {
  int* p = nullptr;
  if (std::popcount(x) > 16) {
    return *p;
  }
  return 0;
}

int negative_popcount_ok(unsigned int x) {
  int* p = nullptr;
  if (__builtin_popcount(x) < 0) {
    return *p;
  }
  return 0;
}

int popcount_32_bad(unsigned int x) {
  int* p = nullptr;
  if (__builtin_popcount(x) == 32) {
    return *p;
  }
  return 0;
}

int popcount_above_32_ok(unsigned int x) {
  int* p = nullptr;
  if (__builtin_popcount(x) > 32) {
    return *p;
  }
  return 0;
}

// the operand is converted to unsigned int first: -1 has 32 bits set
int popcount_converted_char_bad(signed char c) {
  int* p = nullptr;
  if (__builtin_popcount(c) > 8) {
    return *p;
  }
  return 0;
}

// unsigned long has 64 bits on LP64 targets
int popcountl_64_bad(unsigned long x) {
  int* p = nullptr;
  if (__builtin_popcountl(x) == 64) {
    return *p;
  }
  return 0;
}

int popcountl_above_64_ok(unsigned long x) {
  int* p = nullptr;
  if (__builtin_popcountl(x) > 64) {
    return *p;
  }
  return 0;
}

int popcountll_64_bad(unsigned long long x) {
  int* p = nullptr;
  if (__builtin_popcountll(x) == 64) {
    return *p;
  }
  return 0;
}

int popcountll_above_64_ok(unsigned long long x) {
  int* p = nullptr;
  if (__builtin_popcountll(x) > 64) {
    return *p;
  }
  return 0;
}

// the generic builtin counts in the operand's own type
int popcountg_char_8_bad(unsigned char x) {
  int* p = nullptr;
  if (__builtin_popcountg(x) == 8) {
    return *p;
  }
  return 0;
}

int popcountg_char_above_8_ok(unsigned char x) {
  int* p = nullptr;
  if (__builtin_popcountg(x) > 8) {
    return *p;
  }
  return 0;
}

int popcountg_uint128_128_bad(unsigned __int128 x) {
  int* p = nullptr;
  if (__builtin_popcountg(x) == 128) {
    return *p;
  }
  return 0;
}

int popcountg_uint128_above_128_ok(unsigned __int128 x) {
  int* p = nullptr;
  if (__builtin_popcountg(x) > 128) {
    return *p;
  }
  return 0;
}

int count_bits(unsigned int x) { return __builtin_popcount(x); }

// the bounds of a count in a callee are not conditions of the caller's issues
int wrapped_popcount_32_bad(unsigned int x) {
  int* p = nullptr;
  if (count_bits(x) == 32) {
    return *p;
  }
  return 0;
}

int null_deref_after_wrapped_popcount_bad(unsigned int x) {
  int* p = nullptr;
  return count_bits(x) + *p;
}

// the 8-bit count does not bound the 32-bit count of the same value
int popcountg_mixed_width_bad(unsigned int x) {
  int narrow = __builtin_popcountg(static_cast<unsigned char>(x));
  if (__builtin_popcountg(x) > 8) {
    int* p = nullptr;
    return *p;
  }
  return narrow;
}

// nor the count of an operand whose width is not known
int popcountg_mixed_unknown_width_bad(int x) {
  int narrow = __builtin_popcountg(static_cast<unsigned char>(x));
  if (__builtin_popcountg(static_cast<unsigned _BitInt(65)>(x)) > 8) {
    int* p = nullptr;
    return *p;
  }
  return narrow;
}

// a zero extension keeps every bit set, so the two counts are equal
int popcountg_widening_char_ok(unsigned char x) {
  int v = 0;
  int* p = nullptr;
  if (__builtin_popcountg(x) == 3) {
    p = &v;
  }
  if (__builtin_popcountg(static_cast<unsigned int>(x)) == 3) {
    return *p;
  }
  return 0;
}

int popcountg_widening_int_ok(unsigned int x) {
  int v = 0;
  int* p = nullptr;
  if (__builtin_popcountg(x) == 3) {
    p = &v;
  }
  if (__builtin_popcountg(static_cast<unsigned __int128>(x)) == 3) {
    return *p;
  }
  return 0;
}

// so are the counts of one value by different functions
int popcount_and_popcountg_ok(unsigned int x) {
  int v = 0;
  int* p = nullptr;
  if (__builtin_popcount(x) == 3) {
    p = &v;
  }
  if (__builtin_popcountg(x) == 3) {
    return *p;
  }
  return 0;
}

int std_popcount_and_popcountg_ok(unsigned int x) {
  int v = 0;
  int* p = nullptr;
  if (std::popcount(x) == 3) {
    p = &v;
  }
  if (__builtin_popcountg(x) == 3) {
    return *p;
  }
  return 0;
}

// FN: capture keeps no width for _BitInt types, so both operands have the
// same unknown type and their counts are one value
int FN_popcountg_bitint_widths_bad(int x) {
  int narrow = __builtin_popcountg(static_cast<unsigned _BitInt(9)>(x));
  int wide = __builtin_popcountg(static_cast<unsigned _BitInt(65)>(x));
  if (narrow == 9 && wide > 9) {
    int* p = nullptr;
    return *p;
  }
  return wide;
}

int popcountg_same_operand_twice_ok(unsigned char x) {
  int v = 0;
  int* p = nullptr;
  if (__builtin_popcountg(x) == 3) {
    p = &v;
  }
  if (__builtin_popcountg(x) == 3) {
    return *p;
  }
  return 0;
}

// two counts of the same operand are equal
int same_operand_twice_ok(unsigned int x) {
  int v = 0;
  int* p = nullptr;
  if (__builtin_popcount(x) == 3) {
    p = &v;
  }
  if (__builtin_popcount(x) == 3) {
    return *p;
  }
  return 0;
}

} // namespace popcount
