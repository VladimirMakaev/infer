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

// reached through a pointer: the builtin receives that pointer, which typeid tests for null
const char* typeid_pointer_operand(Polymorphic* p) { return typeid(*p).name(); }

// a branch sends the null case to the handler that catches std::bad_typeid
const char* typeid_pointer_operand_caught(Polymorphic* p) {
  try {
    return typeid(*p).name();
  } catch (const std::bad_typeid&) {
    return nullptr;
  }
}

// a break leaves the try: the typeid after the loop is not sent to its handler
const char* typeid_after_break_out_of_try(Polymorphic* p, int n) {
  for (int i = 0; i < n; i++) {
    try {
      if (i == 3) {
        break;
      }
    } catch (const std::bad_typeid&) {
      return nullptr;
    }
  }
  return typeid(*p).name();
}

// the null case goes to the first handler that catches std::bad_typeid, the inner one here
int typeid_inner_handler_among_several(Polymorphic* p) {
  try {
    try {
      (void)typeid(*p);
    } catch (int) {
      return 1;
    } catch (const std::bad_typeid&) {
      return 2;
    }
  } catch (...) {
    return 3;
  }
  return 0;
}
