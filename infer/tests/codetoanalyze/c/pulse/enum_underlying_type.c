/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// an enumeration whose enumerators do not all fit in an int has a wider or unsigned type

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

// a negative status is not a value of the enumeration, but C converts it implicitly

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
