/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// a constant converted to an enumeration takes its value in the compatible
// integer type of the enumeration, as for an integer target: -1 stays an
// ignored constant only when that type is signed

enum Plain { plain_zero, plain_one };
enum Signed { signed_minus_one = -1, signed_zero };
enum __attribute__((packed)) Tiny { tiny_zero, tiny_one };

enum Forward;
enum Forward next_forward(void);
enum Forward { forward_zero, forward_high = 0x80000000u };

enum Plain next_plain(void);
enum Signed next_signed(void);
enum Tiny next_tiny(void);

enum Plain unsigned_enum_minus_one_bad(void) {
  enum Plain value = -1;
  value = next_plain();
  return value;
}

enum Tiny packed_enum_minus_one_bad(void) {
  enum Tiny value = (enum Tiny)(-1);
  value = next_tiny();
  return value;
}

enum Forward forward_enum_minus_one_bad(void) {
  enum Forward value = (enum Forward)(-1);
  value = next_forward();
  return value;
}

enum Signed signed_enum_minus_one_ok(void) {
  enum Signed value = -1;
  value = next_signed();
  return value;
}

enum Tiny packed_enum_wraps_to_seven_ok(void) {
  enum Tiny value = (enum Tiny)263;
  value = next_tiny();
  return value;
}

enum Signed signed_enum_minus_two_bad(void) {
  enum Signed value = -2;
  value = next_signed();
  return value;
}
