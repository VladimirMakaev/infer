/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Pulse evaluates the conversion of a value that is not a constant as the identity. The range of
// the narrower type must then not be assumed of that value when it is already known to be out of
// range: the path is feasible, and so are the bugs after it.

int conversion_range_int(void);
unsigned char conversion_range_byte(void);
void conversion_range_log(unsigned code);

void negative_status_converted_to_unsigned_bad(void) {
  int status = conversion_range_int();
  if (status < 0) {
    unsigned code = (unsigned)status;
    conversion_range_log(code);
    int* p = 0;
    *p = 1;
  }
}

void large_value_stored_as_byte_bad(void) {
  int n = conversion_range_int();
  if (n < 1000) {
    return;
  }
  unsigned char low = (unsigned char)n;
  int* p = 0;
  *p = n;
}

void large_value_stored_and_read_as_byte_bad(void) {
  int n = conversion_range_int();
  if (n < 1000) {
    return;
  }
  unsigned char low = (unsigned char)n;
  int copy = low;
  int* p = 0;
  *p = copy;
}

void encode_two_bytes_bad(unsigned char* out) {
  int n = conversion_range_int();
  if (n > 255) {
    out[0] = (unsigned char)n;
    out[1] = (unsigned char)(n >> 8);
    int* p = 0;
    *p = out[0];
  }
}

void large_value_stored_as_bool_bad(void) {
  int n = conversion_range_int();
  if (n < 2) {
    return;
  }
  _Bool many = n;
  int* p = 0;
  *p = many;
}

static int conversion_range_byte_plus_one(unsigned char b) { return b + 1; }

void large_value_passed_as_byte_bad(void) {
  int c = conversion_range_int();
  if (c < 1000) {
    return;
  }
  int k = conversion_range_byte_plus_one((unsigned char)c);
  int* p = 0;
  *p = k;
}

static int conversion_range_double_plus_one(int c) {
  return conversion_range_byte_plus_one((unsigned char)(c * 2));
}

// the callee computes the value it converts
void large_value_doubled_then_passed_as_byte_bad(void) {
  int c = conversion_range_int();
  if (c < 1000) {
    return;
  }
  int k = conversion_range_double_plus_one(c);
  int* p = 0;
  *p = k;
}

static void conversion_range_store_if_large(unsigned char byte,
                                            int raw,
                                            int* out) {
  if (raw >= 1000) {
    *out = byte;
  }
}

static int conversion_range_choose(unsigned char byte, int raw) {
  if (raw >= 1000) {
    return byte + 1;
  }
  return 0;
}

// the callee's test of [raw] does not bound the converted [byte]: when
// [raw == 1000], [byte] is 232 and the store dereferences null
void exact_alias_callee_bad(void) {
  int raw = conversion_range_int();
  conversion_range_store_if_large((unsigned char)raw, raw, 0);
}

void affine_alias_callee_bad(void) {
  int raw = conversion_range_int();
  conversion_range_store_if_large((unsigned char)raw, raw + 1, 0);
}

void exact_alias_return_bad(void) {
  int raw = conversion_range_int();
  if (conversion_range_choose((unsigned char)raw, raw)) {
    int* p = 0;
    *p = 1;
  }
}

void affine_alias_return_bad(void) {
  int raw = conversion_range_int();
  if (conversion_range_choose((unsigned char)raw, raw + 1)) {
    int* p = 0;
    *p = 1;
  }
}

// the converted value reaches the callee through a local, a return or a field
void converted_local_passed_bad(void) {
  int raw = conversion_range_int();
  unsigned char byte = (unsigned char)raw;
  conversion_range_store_if_large(byte, raw, 0);
}

static unsigned char conversion_range_narrow(int raw) {
  return (unsigned char)raw;
}

void converted_return_passed_bad(void) {
  int raw = conversion_range_int();
  conversion_range_store_if_large(conversion_range_narrow(raw), raw, 0);
}

struct conversion_range_octet {
  unsigned char byte;
};

static void conversion_range_store_field_if_large(
    struct conversion_range_octet* s, int raw, int* out) {
  if (raw >= 1000) {
    *out = s->byte;
  }
}

void converted_field_read_by_callee_bad(void) {
  int raw = conversion_range_int();
  struct conversion_range_octet s;
  s.byte = (unsigned char)raw;
  conversion_range_store_field_if_large(&s, raw, 0);
}

void byte_conversion_then_large_test_bad(void) {
  int n = conversion_range_int();
  unsigned char low = (unsigned char)n;
  if (n > 1000) {
    int* p = 0;
    *p = low;
  }
}

// [n + 1] has no range of its own: storing it as a byte must not bound it
void byte_conversion_of_sum_then_large_test_bad(void) {
  int n = conversion_range_int();
  unsigned char low = (unsigned char)(n + 1);
  if (n > 1000) {
    int* p = 0;
    *p = low;
  }
}

// the range of a value of the narrower type still decides a later test

void byte_result_above_range_ok(void) {
  int c = conversion_range_byte();
  if (c > 255) {
    int* p = 0;
    *p = 1;
  }
}

void byte_read_above_range_ok(unsigned char* bytes) {
  int c = bytes[0];
  if (c > 255) {
    int* p = 0;
    *p = 1;
  }
}

void byte_parameter_above_range_ok(unsigned char b) {
  int c = b;
  if (c > 255) {
    int* p = 0;
    *p = 1;
  }
}

// expected FP: [code] keeps the negative value of [status], so the test takes the branch the
// program never takes; restore when a conversion gives the converted value
void FP_negative_status_tested_as_unsigned_ok(void) {
  int status = conversion_range_int();
  if (status < 0) {
    unsigned code = (unsigned)status;
    if (code < 0x80000000u) {
      int* p = 0;
      *p = 1;
    }
  }
}

// expected silent: reading the byte bounds [n + 1] itself, as the conversion is the identity;
// restore when a conversion gives a value of its own
void FN_byte_read_of_sum_then_large_test_bad(void) {
  int n = conversion_range_int();
  unsigned char low = (unsigned char)(n + 1);
  int copy = low;
  if (n > 1000) {
    int* p = 0;
    *p = copy;
  }
}

// The tests below need the converted value itself to reach the callee: a
// value computed from it, or read without a conversion, is a new value, so the
// callee's range of [converted] still prunes the path where [raw <= -10] and
// the store through null is missed. Restore when that provenance is kept.

static void conversion_range_store_if_negative(unsigned converted,
                                               int raw,
                                               unsigned* out) {
  if (raw <= -10) {
    *out = converted;
  }
}

// expected FN, one added to a converted value: [(unsigned)raw + 1u] is passed
void FN_converted_value_plus_one_passed_bad(void) {
  int raw = conversion_range_int();
  conversion_range_store_if_negative((unsigned)raw + 1u, raw, 0);
}

// expected FN, one added to a converted local: [converted + 1u] is passed
void FN_converted_local_plus_one_passed_bad(void) {
  int raw = conversion_range_int();
  unsigned converted = (unsigned)raw;
  conversion_range_store_if_negative(converted + 1u, raw, 0);
}

static void conversion_range_read_if_negative(unsigned converted,
                                              int raw,
                                              unsigned* in) {
  if (raw <= -10) {
    conversion_range_log(*in + converted);
  }
}

// expected FN, the same with an uninitialized read instead of the null store
void FN_converted_local_plus_one_uninitialized_read_bad(void) {
  int raw = conversion_range_int();
  unsigned converted = (unsigned)raw;
  unsigned uninitialized;
  conversion_range_read_if_negative(converted + 1u, raw, &uninitialized);
}

static void conversion_range_convert_out(int raw, unsigned* out) {
  *out = (unsigned)raw;
}

// expected FN, one added to a value a callee converted into an out-parameter
void FN_out_parameter_plus_one_passed_bad(void) {
  int raw = conversion_range_int();
  unsigned converted;
  conversion_range_convert_out(raw, &converted);
  conversion_range_store_if_negative(converted + 1u, raw, 0);
}

static void conversion_range_convert_plus_one_and_store(int raw,
                                                        unsigned* out) {
  unsigned converted = (unsigned)raw;
  conversion_range_store_if_negative(converted + 1u, raw, out);
}

// expected FN, the conversion and the addition inside an intermediate callee
void FN_conversion_in_intermediate_callee_bad(void) {
  conversion_range_convert_plus_one_and_store(conversion_range_int(), 0);
}

static void conversion_range_read_as_unsigned_if_negative(int* storage,
                                                          int raw,
                                                          unsigned* out) {
  if (raw <= -10) {
    *out = *(unsigned*)storage;
  }
}

// expected FN, an int read through an unsigned pointer: no conversion is
// evaluated at all
void FN_int_read_through_unsigned_pointer_bad(void) {
  int raw = conversion_range_int();
  conversion_range_read_as_unsigned_if_negative(&raw, raw, 0);
}
