/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace mask_conversions {

unsigned int unknown_word();

unsigned long long unknown_doubleword();

// the cast to int makes the masked 0x80000000 negative, and widening it sets bit 40
int sign_extended_mask_bad() {
  unsigned int masked = unknown_word() & 0x80000000u;
  long long widened = static_cast<int>(masked);
  if ((widened & (1LL << 40)) != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// widening an unsigned masked value keeps it, so bit 40 is clear
int zero_extended_mask_ok() {
  unsigned long long widened = unknown_word() & 0x80000000u;
  if ((widened & (1ULL << 40)) != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// narrowing 2^32 gives 0, so the or with 0 is 0 while the wide value is not
int or_zero_after_narrowing_bad() {
  unsigned long long wide = unknown_doubleword();
  unsigned int narrow = static_cast<unsigned int>(wide);
  if (wide != 0 && (0u | narrow) == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the conversion to bool gives 1 when the masked bit is set
int masked_bool_low_bit_bad() {
  bool set = unknown_word() & 0x80u;
  if ((set & 1) != 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

} // namespace mask_conversions
