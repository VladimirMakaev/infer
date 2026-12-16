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

// evaluated at run time: the operand is an argument of the builtin
const char* typeid_polymorphic_operand(Polymorphic& p) { return typeid(p).name(); }

// a non-polymorphic operand is not evaluated, so it is not passed
const char* typeid_non_polymorphic_operand(NonPolymorphic& p) {
  return typeid(p).name();
}

bool typeid_type_operand(Polymorphic& p) { return typeid(p) == typeid(NonPolymorphic); }

const std::type_info& typeid_bound_to_reference() { return typeid(int); }

// a polymorphic prvalue is not evaluated either: no constructor call, no argument
const char* typeid_polymorphic_prvalue_operand() { return typeid(Polymorphic()).name(); }

// reached through a pointer: the builtin receives that pointer, which typeid tests for null
const char* typeid_pointer_operand(Polymorphic* p) { return typeid(*p).name(); }

// also through a cast or either arm of a conditional
const char* typeid_pointer_operand_through_cast(Polymorphic* p) {
  return typeid(static_cast<const Polymorphic&>(*p)).name();
}

const char* typeid_pointer_operand_in_conditional(Polymorphic* p, Polymorphic& r, bool b) {
  return typeid(b ? *p : r).name();
}

// the std::bad_typeid of a null pointer is not modelled: no exceptional edge to the handler
int typeid_pointer_operand_in_try(Polymorphic* p) {
  try {
    (void)typeid(*p);
  } catch (const std::bad_typeid&) {
    return 1;
  }
  return 0;
}
