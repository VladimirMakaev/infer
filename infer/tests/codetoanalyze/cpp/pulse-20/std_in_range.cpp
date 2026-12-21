/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <bit>
#include <cstdint>
#include <cstdlib>
#include <utility>

extern void __infer_taint_sink(int);

namespace std_in_range {

// A pointer is stored in an integer handle, and decoded after a representability check that the
// types decide: every std::uint64_t fits in a 64-bit std::uintptr_t.
struct Entry {
  int value;
};
using Handle = std::uint64_t;

Handle encode(Entry* e) {
  return std::bit_cast<Handle>(reinterpret_cast<std::uintptr_t>(e));
}

Entry* decode(Handle h) {
  if (!std::in_range<std::uintptr_t>(h)) {
    return nullptr;
  }
  return reinterpret_cast<Entry*>(std::bit_cast<std::uintptr_t>(h));
}

void finalize(Handle h) { decode(h)->value = 1; }

int roundtrip_live_local_ok() {
  Entry e{};
  const Handle h = encode(&e);
  if (h == 0) {
    return 0;
  }
  finalize(h);
  return e.value;
}

// FN: std::bit_cast is an unknown call when the standard library is not analysed, so the null
// pointer is lost in the round trip
void FN_roundtrip_null_bad() { finalize(encode(nullptr)); }

// the same round trip through reinterpret_cast keeps the pointer
Handle encode_cast(Entry* e) { return reinterpret_cast<std::uintptr_t>(e); }

Entry* decode_cast(Handle h) {
  if (!std::in_range<std::uintptr_t>(h)) {
    return nullptr;
  }
  return reinterpret_cast<Entry*>(static_cast<std::uintptr_t>(h));
}

void finalize_cast(Handle h) { decode_cast(h)->value = 1; }

int cast_roundtrip_live_local_ok() {
  Entry e{};
  finalize_cast(encode_cast(&e));
  return e.value;
}

void cast_roundtrip_null_bad() { finalize_cast(encode_cast(nullptr)); }

void in_range_wider_type_ok(std::uint32_t v) {
  if (!std::in_range<std::int64_t>(v)) {
    int* p = nullptr;
    *p = 1;
  }
}

void in_range_wider_type_bad(std::uint32_t v) {
  if (std::in_range<std::int64_t>(v)) {
    int* p = nullptr;
    *p = 1;
  }
}

// the types do not decide: v can be out of range
void in_range_narrower_type_bad(std::int64_t v) {
  if (!std::in_range<std::int32_t>(v)) {
    int* p = nullptr;
    *p = 1;
  }
}

// Values are not used: the translation drops the conversion to bool, so n is 256 for the analysis
// but 255 in the program.
void in_range_erased_bool_conversion_bad() {
  unsigned n = 254u + static_cast<unsigned>(static_cast<bool>(2));
  if (std::in_range<std::uint8_t>(n)) {
    int* p = nullptr;
    *p = 1;
  }
}

// FP: constants are not used either, for the same reason
void FP_in_range_constant_out_of_range_ok() {
  if (std::in_range<std::uint8_t>(300)) {
    int* p = nullptr;
    *p = 1;
  }
}

// the std::cmp_* functions are never decided by the types alone
void cmp_equal_erased_bool_conversion_bad() {
  unsigned n = static_cast<unsigned>(static_cast<bool>(2));
  if (std::cmp_equal(n, 1u)) {
    int* p = nullptr;
    *p = 1;
  }
}

void cmp_equal_erased_bool_conversion_pruned_bad(unsigned n) {
  if (n == static_cast<unsigned>(static_cast<bool>(2)) && std::cmp_equal(n, 1u)) {
    int* p = nullptr;
    *p = 1;
  }
}

// std::bit_cast returns an unknown value: copying the value the analysis has for its argument would
// copy the values of the erased conversions too (1, 1, 0 and 1 in the program)
void bit_cast_erased_bool_bad() {
  const std::uint64_t x = static_cast<std::uint64_t>(static_cast<bool>(2));
  if (std::bit_cast<std::uint64_t>(x) == 1) {
    int* p = nullptr;
    *p = 1;
  }
}

void bit_cast_truncated_bool_bad() {
  const std::uint64_t x = static_cast<unsigned char>(static_cast<bool>(256));
  if (std::bit_cast<std::uint64_t>(x) == 1) {
    int* p = nullptr;
    *p = 1;
  }
}

void bit_cast_erased_float_bad() {
  const std::uint64_t x = static_cast<std::uint64_t>(0.75);
  if (std::bit_cast<std::uint64_t>(x) == 0) {
    int* p = nullptr;
    *p = 1;
  }
}

int bit_cast_erased_multiplier_ok() {
  int x = 7;
  const std::uintptr_t m = static_cast<unsigned char>(static_cast<bool>(256));
  const std::uintptr_t bits = reinterpret_cast<std::uintptr_t>(&x) * m;
  return *std::bit_cast<int*>(bits);
}

// FN: same reason as FN_roundtrip_null_bad
int FN_bit_cast_null_integer_to_pointer_bad() {
  const std::uintptr_t zero = 0;
  return *std::bit_cast<int*>(zero);
}

// a bit_cast from a class is an unknown call, through which the taint of its argument, a tainted
// reference, flows to the pointer it returns
struct Address {
  const char* pointer;
};

void bit_cast_class_taint_bad() {
  const auto* address = reinterpret_cast<const Address*>(std::getenv("VALUE"));
  const char* p = std::bit_cast<const char*>(*address);
  __infer_taint_sink(static_cast<int>(reinterpret_cast<std::uintptr_t>(p)));
}

} // namespace std_in_range
