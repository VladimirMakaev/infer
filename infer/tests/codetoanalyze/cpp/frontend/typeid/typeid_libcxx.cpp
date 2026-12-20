/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// typeid with libc++'s std::type_info (the test's -isystem .../c++/v1). The builtin returns the
// address of the type_info object and reads no field of it.
#include <typeinfo>

struct Polymorphic {
  virtual ~Polymorphic() {}
  int f;
};

struct NonPolymorphic {
  int f;
};

// evaluated at run time: the operand is an argument of the builtin, followed by 0 as typeid does
// not test its address for null
const char* typeid_polymorphic_operand(Polymorphic& p) { return typeid(p).name(); }

// reached through a pointer with unary *: the third argument 1 says that typeid tests the pointer
// for null first
const char* typeid_polymorphic_deref_operand(Polymorphic* p) { return typeid(*p).name(); }

// a non-polymorphic operand is not evaluated, clang still gives it
const char* typeid_non_polymorphic_operand(NonPolymorphic& p) {
  return typeid(p).name();
}

bool typeid_type_operand(Polymorphic& p) { return typeid(p) == typeid(NonPolymorphic); }

const std::type_info& typeid_bound_to_reference() { return typeid(int); }
