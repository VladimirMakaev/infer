/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// an enumerator above INT_MAX makes the enumeration unsigned or wider

enum enum_underlying_type_flags { FLAG_LOW = 1, FLAG_HIGH = 0x80000000u };

enum enum_underlying_type_flags enum_underlying_type_get_flags(void);

void unsigned_enum_negative_ok(void) {
  enum enum_underlying_type_flags flags = enum_underlying_type_get_flags();
  if ((long long)flags < 0) {
    int* p = 0;
    *p = 1;
  }
}

void unsigned_enum_high_bit_bad(void) {
  enum enum_underlying_type_flags flags = enum_underlying_type_get_flags();
  if (flags > 0x7fffffffu) {
    int* p = 0;
    *p = 1;
  }
}

// C converts a negative status implicitly, though it is not an enumerator

enum enum_underlying_type_status { STATUS_OK, STATUS_RETRY };

int enum_underlying_type_get_int(void);

void negative_status_stored_into_enum_bad(void) {
  int rc = enum_underlying_type_get_int();
  if (rc < 0) {
    enum enum_underlying_type_status status = rc;
    int* p = 0;
    *p = (int)status;
  }
}

enum enum_underlying_type_status enum_underlying_type_do_op(void) {
  int rc = enum_underlying_type_get_int();
  if (rc < 0) {
    return rc;
  }
  return STATUS_OK;
}

void failing_op_result_bad(void) {
  if (enum_underlying_type_do_op() != STATUS_OK) {
    int* p = 0;
    *p = 1;
  }
}

// a packed enumeration has the width of its compatible type, unsigned char here

enum __attribute__((packed)) enum_underlying_type_tiny { TINY_ZERO, TINY_ONE };

void packed_enum_conversion_wraps_bad(void) {
  enum enum_underlying_type_tiny tiny = (enum enum_underlying_type_tiny)257;
  if (tiny == 1) {
    int* p = 0;
    *p = 1;
  }
}

void packed_enum_conversion_unwrapped_ok(void) {
  enum enum_underlying_type_tiny tiny = (enum enum_underlying_type_tiny)257;
  if (tiny == 257) {
    int* p = 0;
    *p = 1;
  }
}

// an enumeration used before its definition has the type of its definition

enum enum_underlying_type_forward;

enum enum_underlying_type_forward enum_underlying_type_get_forward(void);

enum enum_underlying_type_forward { FORWARD_LOW, FORWARD_HIGH = 0x80000000u };

void forward_enum_high_value_bad(void) {
  if ((long long)enum_underlying_type_get_forward() > 2147483647LL) {
    int* p = 0;
    *p = 1;
  }
}

void forward_enum_negative_ok(void) {
  if ((long long)enum_underlying_type_get_forward() < 0) {
    int* p = 0;
    *p = 1;
  }
}
