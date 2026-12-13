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
