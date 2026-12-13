/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// a conversion to _Bool gives 0 or 1, whether the operand is a literal or a
// computed value

int bool_literal_two_bad() {
  _Bool b = 2;
  if (b == 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_from_variable_two_bad() {
  int v = 2;
  _Bool b = v;
  if (b == 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_copy_bad() {
  int v = 5;
  _Bool a = v;
  _Bool b = a;
  if (b == 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int mixed_bool_bad() {
  _Bool from_literal = 2;
  int value = 2;
  _Bool from_variable = value;
  if (from_literal == from_variable) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int mixed_bool_ok() {
  _Bool from_literal = 2;
  int value = 2;
  _Bool from_variable = value;
  if (from_literal != from_variable) {
    int* p = 0;
    return *p;
  }
  return 0;
}

// not a constant: [b] can be 1
int bool_of_parameter_bad(int x) {
  _Bool b = x;
  if (b == 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_zero_ok() {
  int v = 0;
  _Bool b = v;
  if (b != 0) {
    int* p = 0;
    return *p;
  }
  return 0;
}

// the whole operand is converted, also when its parts initialize the
// destination themselves

int ternary_bool_bad(int flag) {
  _Bool b = flag ? 2 : 3;
  if (b == 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int ternary_bool_ok(int flag) {
  _Bool b = flag ? 2 : 3;
  if (b != 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int ternary_mixed_bool_bad(int flag) {
  _Bool b = flag ? 2 : 3;
  _Bool literal = 2;
  if (b == literal) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int ternary_mixed_bool_ok(int flag) {
  _Bool b = flag ? 2 : 3;
  _Bool literal = 2;
  if (b != literal) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int assigned_ternary_bool_bad(int flag) {
  _Bool b = 0;
  b = flag ? 2 : 3;
  if (b == 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int gnu_ternary_bool_bad(int flag) {
  _Bool b = (flag ? 2 : 3) ?: 4;
  if (b == 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_array_element_bad(int flag) {
  _Bool values[2] = {flag ? 2 : 3, 4};
  if (values[0] == 1 && values[1] == 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_array_element_ok(int flag) {
  _Bool values[2] = {flag ? 2 : 3, 4};
  if (values[0] != 1 || values[1] != 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

static _Bool bool_of_ternary(int flag) { return flag ? 4 : 8; }

int returned_ternary_bool_bad() {
  if (bool_of_ternary(5) == 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int returned_ternary_bool_ok(int flag) {
  if (bool_of_ternary(flag) != 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

// a conversion is a value on the same path: five of them stay within the
// disjunct budget

extern void bool_conversion_note(_Bool b);

int five_converted_arguments_bad(int a, int b, int c, int d, int e) {
  bool_conversion_note(a);
  bool_conversion_note(b);
  bool_conversion_note(c);
  bool_conversion_note(d);
  bool_conversion_note(e);
  if (!a && !b && !c && !d && !e) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int five_converted_arguments_ok(int a, int b, int c, int d, int e) {
  bool_conversion_note(a);
  bool_conversion_note(b);
  bool_conversion_note(c);
  bool_conversion_note(d);
  bool_conversion_note(e);
  if (!a && !b && !c && !d && !e && (a || e)) {
    int* p = 0;
    return *p;
  }
  return 0;
}

// a condition only tests the truth of the operand, which keeps its
// translation

int converted_and_condition_bad(int flag) {
  int* p = 0;
  if ((_Bool)(flag && *p)) {
    return 1;
  }
  return 0;
}

int converted_and_condition_ok() {
  int flag = 0;
  int* p = 0;
  if ((_Bool)(flag && *p)) {
    return 1;
  }
  return 0;
}

// the conversion happens before the later operations

int minus_one_bool_into_unsigned_bad() {
  unsigned v = (_Bool)-1;
  if (v == 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int complement_of_bool_byte_bad() {
  unsigned char v = ~(_Bool)256;
  if (v == 254) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int complement_of_bool_word_bad() {
  unsigned v = ~(_Bool)0x100000000ULL;
  if (v == 4294967294u) {
    int* p = 0;
    return *p;
  }
  return 0;
}

// (int)0.5 is 0 in C, but the frontend ignores the floating-point conversion,
// and the conversion to _Bool keeps 0.5 as before: an integer that holds 0.5
// contradicts its type in the analysis, which stops the path, so neither
// [b != 1] nor [b == 1] is taken

int FN_bool_of_fraction_bad() {
  _Bool b = (int)0.5;
  if (b != 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_of_fraction_ok() {
  _Bool b = (int)0.5;
  if (b == 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int FN_bool_of_negated_fraction_bad() {
  _Bool b = (int)-0.5;
  if (b != 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_of_negated_fraction_ok() {
  _Bool b = (int)-0.5;
  if (b == 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int FN_bool_of_float_variable_bad() {
  float f = 0.5f;
  _Bool b = (int)f;
  if (b != 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_of_float_variable_ok() {
  float f = 0.5f;
  _Bool b = (int)f;
  if (b == 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

// the operand below is 0 in C, but the frontend computes another value for it
// (an ignored floating-point conversion, a character literal widened as
// unsigned, _BitInt(8) not narrowed, the imaginary part of a real): the
// conversion keeps that value, so [b != 1] stays open and [b == 1] false

// (float)33554434 is 33554432, but the frontend computes the difference
// below as 2
int bool_of_rounded_float_difference_bad() {
  int n = 33554432;
  _Bool b = (int)(float)33554434 - n;
  if (b != 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_of_rounded_float_difference_ok() {
  int n = 33554432;
  _Bool b = (int)(float)33554434 - n;
  if (b == 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_through_float_bad() {
  _Bool b = (unsigned char)(int)(float)67108863;
  if (b != 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_through_float_ok() {
  _Bool b = (unsigned char)(int)(float)67108863;
  if (b == 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_of_char_widened_bad() {
  _Bool b = ~(long)'\xff';
  if (b != 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_of_char_widened_ok() {
  _Bool b = ~(long)'\xff';
  if (b == 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_of_bit_int_bad() {
  _Bool b = (unsigned _BitInt(8))256;
  if (b != 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_of_bit_int_ok() {
  _Bool b = (unsigned _BitInt(8))256;
  if (b == 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_of_imaginary_part_bad() {
  _Bool b = __imag__ 2;
  if (b != 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

// bool_stale_value_compare: a computed operand whose value in the analysis can
// differ from C (owned by the narrowing design). Narrowing the known value 256
// to unsigned char is evaluated (a constant is wrapped again at a conversion to
// an unsigned type), so [b] is 0 as in C

int bool_stale_value_compare_eq_ok() {
  unsigned x = 256u;
  _Bool b = (unsigned char)x;
  if (b == 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_stale_value_compare_ne_bad() {
  unsigned x = 256u;
  _Bool b = (unsigned char)x;
  if (b != 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

// x + 1u is 0 in C, but the analysis computes unsigned arithmetic without
// wrapping around, also in a variable that holds it: the conversion of an
// operand of an unsigned type keeps the value, here 2^32, which is nonzero
// exactly when 1 is not

int bool_stale_value_compare_wrap_eq_ok() {
  unsigned x = 4294967295u;
  _Bool b = x + 1u;
  if (b == 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_stale_value_compare_wrap_ne_bad() {
  unsigned x = 4294967295u;
  _Bool b = x + 1u;
  if (b != 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_stale_value_compare_wrapped_variable_eq_ok() {
  unsigned x = 4294967295u;
  unsigned y = x + 1u;
  _Bool b = y;
  if (b == 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_stale_value_compare_wrapped_variable_ne_bad() {
  unsigned x = 4294967295u;
  unsigned y = x + 1u;
  _Bool b = y;
  if (b != 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

// the same when x is known only afterwards
int bool_stale_value_compare_wrap_unknown_ok(unsigned x) {
  _Bool b = x + 1u;
  if (x == 4294967295u && b == 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_stale_value_compare_wrap_unknown_bad(unsigned x) {
  _Bool b = x + 1u;
  if (x == 4294967295u && b != 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

// a test of the truth of x + 1u keeps the value too, so it agrees with [b]
int bool_wrap_tested_in_condition_bad() {
  unsigned x = 4294967295u;
  _Bool b = x + 1u;
  if (b ? (_Bool)(x + 1u) : !(_Bool)(x + 1u)) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_wrap_tested_in_condition_ok() {
  unsigned x = 4294967295u;
  _Bool b = x + 1u;
  if (!(b ? (_Bool)(x + 1u) : !(_Bool)(x + 1u))) {
    int* p = 0;
    return *p;
  }
  return 0;
}

// constants, floating-point values, pointers and compound assignments convert
// to 1 like other nonzero operands

int bool_of_character_literal_bad() {
  _Bool left = '\2';
  _Bool right = 2;
  if (left == right) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_of_character_literal_ok() {
  _Bool left = '\2';
  _Bool right = 2;
  if (left != right) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_of_complement_bad() {
  _Bool left = ~0;
  _Bool right = -1;
  if (left == right) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_of_complement_ok() {
  _Bool left = ~0;
  _Bool right = -1;
  if (left != right) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_of_double_bad() {
  _Bool left = 2.0;
  _Bool right = 2;
  if (left == right) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_of_double_ok() {
  _Bool left = 2.0;
  _Bool right = 2;
  if (left != right) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_of_address_bad() {
  int obj = 0;
  _Bool left = &obj;
  _Bool right = 2;
  if (left == right) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_of_address_ok() {
  int obj = 0;
  _Bool left = &obj;
  _Bool right = 2;
  if (left != right) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_compound_assignment_bad() {
  _Bool left = 1;
  left += 1;
  _Bool right = 2;
  if (left == right) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int bool_compound_assignment_ok() {
  _Bool left = 1;
  left += 1;
  _Bool right = 2;
  if (left != right) {
    int* p = 0;
    return *p;
  }
  return 0;
}

// a pointer converted to _Bool still guards it
int pointer_kept_in_bool_ok(int* q) {
  _Bool valid = q;
  if (valid) {
    return *q;
  }
  return 0;
}

static _Bool is_valid(int* q) { return q; }

int pointer_tested_by_callee_ok(int* q) {
  if (is_valid(q)) {
    return *q;
  }
  return 0;
}

int pointer_tested_by_callee_bad() {
  int* q = 0;
  if (!is_valid(q)) {
    return *q;
  }
  return 0;
}

// i is 0 in C, but the conversion of f to int is ignored and i keeps 0.5: an
// integer that holds 0.5 contradicts its type in the analysis, which stops the
// path before [b] is computed, so [b] does not follow the stale value

int bool_stale_value_compare_float_eq_ok() {
  float f = 0.5f;
  int i = f;
  _Bool b = i;
  if (b == 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}

int FN_bool_stale_value_compare_float_ne_bad() {
  float f = 0.5f;
  int i = f;
  _Bool b = i;
  if (b != 1) {
    int* p = 0;
    return *p;
  }
  return 0;
}
