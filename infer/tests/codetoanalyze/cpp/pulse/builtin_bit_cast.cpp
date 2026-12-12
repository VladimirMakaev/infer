/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// __builtin_bit_cast applied to an lvalue is clang's LValueToRValueBitCast: read the operand's
// object representation and reinterpret it as the target type. The reinterpretation is below
// SIL's level of detail, but the READ is not optional -- without it the operand's ADDRESS
// stands in for its value, and returning it is reported as a stack address escaping.
//
// This is not an exotic corner: arm_neon.h builds the result of every NEON intrinsic with
// __builtin_bit_cast over a materialised temporary, so on an aarch64 target it made ordinary
// functions returning a scalar or a SIMD value by value report. The cases here are the
// portable reduction of that -- no NEON, no aarch64, so they run in the normal x86 suite.
//
// no <cstdint> and no std:: here: this file is also compiled with -std=c++11 by the pulse-11
// case, and __builtin_bit_cast is a builtin available in every language mode.

namespace builtin_bit_cast {

unsigned long long src();
double dsrc();

struct Pair {
  unsigned a, b;
};
Pair psrc();

// the operand is a named local
double bit_cast_local_ok() {
  unsigned long long x = src();
  return __builtin_bit_cast(double, x);
}

// the operand is a materialised temporary: the shape arm_neon.h produces
double bit_cast_temporary_ok() { return __builtin_bit_cast(double, src()); }

// the operand is bound to a const reference
double bit_cast_ref_to_temporary_ok() {
  const unsigned long long& r = src();
  return __builtin_bit_cast(double, r);
}

// struct in, scalar out. The dereference exemption for structs is on the type PRODUCED, not
// the one consumed, so this still has to load: a struct address standing in for a double is
// exactly the bug.
double bit_cast_struct_to_scalar_ok() { return __builtin_bit_cast(double, psrc()); }

// scalar in, struct out: SIL carries a struct as its address, so no load here
Pair bit_cast_scalar_to_struct_ok() { return __builtin_bit_cast(Pair, src()); }

// chained, the way the intrinsics chain them
double bit_cast_chained_ok() {
  return __builtin_bit_cast(double,
                            __builtin_bit_cast(unsigned long long, dsrc()));
}

// ------------------------------- true positive controls -------------------------------

int* address_of_local_bad() {
  int x = 3;
  return &x;
}

const double* address_of_local_double_bad() {
  double d = 1.0;
  return &d;
}

// A SCALAR return type that really does carry a stack address out. This is the control
// against "fixing" the family above by suppressing the report whenever the return type is a
// scalar -- that rule looks right and would silence this real bug.
long address_of_local_as_integer_bad() {
  int x = 3;
  return (long)&x;
}

long address_of_temporary_as_integer_bad() {
  return (long)&(const int&)42;
}

// ------------------------------ struct in, struct out ------------------------

struct Wide {
  unsigned long long w;
};

// no load, and the result has the TARGET type -- the field read here exists
// only in the target type
unsigned long long bit_cast_struct_to_struct_field_ok() {
  return __builtin_bit_cast(Wide, psrc()).w;
}

unsigned long long bit_cast_struct_to_struct_local_ok() {
  Pair p = psrc();
  Wide w = __builtin_bit_cast(Wide, p);
  return w.w;
}

// the result keeps the operand's address, but the cast still reads the operand
unsigned long long bit_cast_struct_from_null_bad() {
  Pair* p = nullptr;
  Wide w = __builtin_bit_cast(Wide, *p);
  return w.w;
}

unsigned long long bit_cast_struct_from_deleted_bad() {
  Pair* p = new Pair{1, 2};
  delete p;
  Wide w = __builtin_bit_cast(Wide, *p);
  return w.w;
}

unsigned long long bit_cast_struct_from_valid_pointer_ok() {
  Pair* p = new Pair{1, 2};
  Wide w = __builtin_bit_cast(Wide, *p);
  delete p;
  return w.w;
}

// a volatile operand at a fixed non-zero address is a device register, as for
// a volatile load
struct Reg {
  unsigned payload;
};

struct OtherReg {
  unsigned word;
};

void bit_cast_mmio_class_ok() {
  auto* src = reinterpret_cast<volatile Reg*>(0x40000000);
  OtherReg result = __builtin_bit_cast(OtherReg, *src);
  (void)sizeof(result);
}

void bit_cast_mmio_scalar_ok() {
  auto* src = reinterpret_cast<volatile unsigned*>(0x40000000);
  OtherReg result = __builtin_bit_cast(OtherReg, *src);
  (void)sizeof(result);
}

void bit_cast_volatile_null_bad() {
  volatile Reg* src = nullptr;
  OtherReg result = __builtin_bit_cast(OtherReg, *src);
  (void)sizeof(result);
}

} // namespace builtin_bit_cast
