/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A pointer is stored in an integer handle and decoded after a representability check against
// an unsigned maximum, spelled ~(T)0 as libstdc++'s __int_traits<T>::__max does, or (T)~0 as
// libc++'s numeric_limits<T>::max() does. No C++ standard headers.

namespace unsigned_bitnot_constant {

struct Entry {
  int value;
};
using Handle = unsigned long;

template <typename T>
struct bitnot_limits {
  static const T max_value = ~(T)0;
  static const T min_value = (T)0;
};

template <typename T>
struct cast_limits {
  static const T max_value = (T)~0;
  static const T min_value = (T)0;
};

template <typename Limits, typename T>
bool fits(T t) {
  return Limits::min_value <= t && t <= Limits::max_value;
}

Handle encode(Entry* e) { return reinterpret_cast<Handle>(e); }

template <typename Limits>
Entry* decode(Handle h) {
  if (!fits<Limits>(h)) {
    return nullptr;
  }
  return reinterpret_cast<Entry*>(h);
}

template <typename Limits>
void finalize(Handle h) {
  decode<Limits>(h)->value = 1;
}

// the handle of a live local is non-zero and always fits
int checked_roundtrip_bitnot_limits_ok() {
  Entry e{};
  const Handle h = encode(&e);
  if (h == 0) {
    return 0;
  }
  finalize<bitnot_limits<unsigned long>>(h);
  return e.value;
}

int checked_roundtrip_cast_limits_ok() {
  Entry e{};
  const Handle h = encode(&e);
  if (h == 0) {
    return 0;
  }
  finalize<cast_limits<unsigned long>>(h);
  return e.value;
}

// a null pointer survives the round trip and the check, and is dereferenced
void checked_roundtrip_null_bitnot_limits_bad() {
  finalize<bitnot_limits<unsigned long>>(encode(nullptr));
}

void checked_roundtrip_null_cast_limits_bad() {
  finalize<cast_limits<unsigned long>>(encode(nullptr));
}

// every unsigned long fits in unsigned long
void fits_same_type_bitnot_limits_ok(unsigned long v) {
  if (!fits<bitnot_limits<unsigned long>>(v)) {
    int* p = nullptr;
    *p = 1;
  }
}

// the arithmetic fact alone
void bitnot_unsigned_max_ok() {
  const unsigned long m = ~(unsigned long)0;
  if (m != 18446744073709551615UL) {
    int* p = nullptr;
    *p = 1;
  }
}

void bitnot_unsigned_max_bad() {
  const unsigned long m = ~(unsigned long)0;
  if (m == 18446744073709551615UL) {
    int* p = nullptr;
    *p = 1;
  }
}

void neg_unsigned_max_ok() {
  const unsigned int m = -1u;
  if (m != 4294967295u) {
    int* p = nullptr;
    *p = 1;
  }
}

void neg_unsigned_max_bad() {
  const unsigned int m = -1u;
  if (m == 4294967295u) {
    int* p = nullptr;
    *p = 1;
  }
}

// arithmetic on the maximum wraps around
void complement_plus_one_is_zero_bad() {
  unsigned x = ~0u;
  if (x + 1u == 0u) {
    int* p = nullptr;
    *p = 1;
  }
}

void complement_plus_one_is_zero_ok() {
  unsigned x = ~0u;
  if (x + 1u != 0u) {
    int* p = nullptr;
    *p = 1;
  }
}

// the translation keeps 2 for (bool)2: the negation, 4294967295, must not be folded to 4294967294
void negated_bool_conversion_bad() {
  if (-(unsigned)(bool)2 != 4294967294u) {
    int* p = nullptr;
    *p = 1;
  }
}

void negated_bool_conversion_ok() {
  if (-(unsigned)(bool)2 == 4294967294u) {
    int* p = nullptr;
    *p = 1;
  }
}

// signed ~ is -x-1: must stay reported
void bitnot_signed_bad() {
  const long m = ~0L;
  if (m == -1) {
    int* p = nullptr;
    *p = 1;
  }
}

} // namespace unsigned_bitnot_constant
