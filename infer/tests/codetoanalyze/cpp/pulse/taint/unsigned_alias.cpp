/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

extern int __infer_taint_source();
extern void __infer_taint_sink(unsigned);

namespace unsigned_alias {

// the value read through an unsigned lvalue carries the taint of the object

void converted_value_bad() {
  __infer_taint_sink((unsigned)__infer_taint_source());
}

void read_through_unsigned_lvalue_bad() {
  int x = __infer_taint_source();
  unsigned u = *reinterpret_cast<unsigned*>(&x);
  __infer_taint_sink(u);
}

void byte_read_bad() {
  int x = __infer_taint_source();
  unsigned char u = *reinterpret_cast<unsigned char*>(&x);
  __infer_taint_sink(u);
}

void signed_value_bad() {
  int x = __infer_taint_source();
  __infer_taint_sink(x);
}

// a value converted from another period of the type is a new value, which keeps the taint, also
// when the conversion happens in a callee

void narrowed_large_value_bad() {
  int x = __infer_taint_source();
  if (x >= 1000 && x < 1024) {
    __infer_taint_sink((unsigned char)x);
  }
}

static unsigned char low_byte_of_second_block(int x) {
  if (x < 256 || x > 511) {
    return 0;
  }
  return (unsigned char)x;
}

void narrowed_in_callee_bad() {
  __infer_taint_sink(low_byte_of_second_block(__infer_taint_source()));
}

static unsigned char low_byte(int x) { return (unsigned char)x; }

void converted_in_callee_bad() { __infer_taint_sink(low_byte(__infer_taint_source())); }

// an object read after another one held an equal value does not get its taint

void independent_equal_value_ok() {
  int y = 0;
  int x = __infer_taint_source();
  if (x == 0) {
    unsigned t = *reinterpret_cast<unsigned*>(&x);
    (void)t;
  }
  __infer_taint_sink(*reinterpret_cast<unsigned*>(&y));
}

void independent_equal_negative_value_ok() {
  int y = -1;
  int x = __infer_taint_source();
  if (x == -1) {
    unsigned t = *reinterpret_cast<unsigned*>(&x);
    (void)t;
  }
  __infer_taint_sink(*reinterpret_cast<unsigned*>(&y));
}

void independent_equal_byte_ok() {
  int y = 0;
  int x = __infer_taint_source();
  if (x == 0) {
    unsigned char t = *reinterpret_cast<unsigned char*>(&x);
    (void)t;
  }
  __infer_taint_sink(*reinterpret_cast<unsigned char*>(&y));
}

} // namespace unsigned_alias
