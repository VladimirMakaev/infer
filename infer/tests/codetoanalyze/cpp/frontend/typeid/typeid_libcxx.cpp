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

// an exceptional edge sends the null case to the handler that catches std::bad_typeid
const char* typeid_pointer_operand_caught(Polymorphic* p) {
  try {
    const char* name = typeid(*p).name();
    return name;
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

// leaving the body calls the cleanup function of the local first: no edge to the handler
static void cleanup_int(int* value) {}

int typeid_after_cleanup_local_not_sent(Polymorphic* p) {
  try {
    int value __attribute__((cleanup(cleanup_int))) = 0;
    (void)typeid(*p);
  } catch (const std::bad_typeid&) {
    return 1;
  }
  return 0;
}

// the storage of the new-expression is released when its initialization throws: no edge
struct Allocated {
  explicit Allocated(const std::type_info* info) : info(info) {}
  const std::type_info* info;
};

int typeid_in_new_expression_not_sent(Polymorphic* p) {
  try {
    delete new Allocated(&typeid(*p));
  } catch (const std::bad_typeid&) {
    return 1;
  }
  return 0;
}

// a call in the handler may throw to a try around it: no edge
int handler_value();

int typeid_handler_with_call_not_sent(Polymorphic* p) {
  try {
    (void)typeid(*p);
  } catch (const std::bad_typeid&) {
    return handler_value();
  }
  return 0;
}

// a typeid in a default argument of the constructor of a new-expression: no edge either
Polymorphic* global_polymorphic;

struct DefaultArgument {
  explicit DefaultArgument(const std::type_info* info = &typeid(*global_polymorphic)) {}
};

int typeid_in_default_argument_of_new_not_sent() {
  try {
    delete new DefaultArgument();
  } catch (const std::bad_typeid&) {
    return 1;
  }
  return 0;
}

// the handler names its parameter, which the frontend does not bind: no edge
const std::bad_typeid* last_error;

int typeid_handler_naming_parameter_not_sent(Polymorphic* p) {
  try {
    (void)typeid(*p);
  } catch (const std::bad_typeid& error) {
    last_error = &error;
    return 1;
  }
  return 0;
}

// a parameter of class type is copied from the exception object and destroyed: no edge
int typeid_handler_by_value_not_sent(Polymorphic* p) {
  try {
    (void)typeid(*p);
  } catch (std::bad_typeid) {
    return 1;
  }
  return 0;
}

// typeid tests the address of the glvalue: a cast that changes only the type keeps the pointer
int typeid_qualification_cast_caught(Polymorphic* p) {
  try {
    (void)typeid(static_cast<const Polymorphic&>(*p));
  } catch (const std::bad_typeid&) {
    return 1;
  }
  return 0;
}

// a reference dynamic_cast throws std::bad_cast before typeid tests anything: no edge
struct DerivedPolymorphic : Polymorphic {};

int typeid_reference_dynamic_cast_not_sent(Polymorphic* p) {
  try {
    (void)typeid(dynamic_cast<DerivedPolymorphic&>(*p));
  } catch (const std::bad_typeid&) {
    return 1;
  }
  return 0;
}

// nor when it is one arm of a conditional
int typeid_dynamic_cast_arm_not_sent(DerivedPolymorphic* d, Polymorphic* p, bool b) {
  try {
    (void)typeid(b ? *d : dynamic_cast<DerivedPolymorphic&>(*p));
  } catch (const std::bad_typeid&) {
    return 1;
  }
  return 0;
}

// a class conversion can move the address: no edge
int typeid_base_conversion_not_sent(DerivedPolymorphic* d) {
  try {
    (void)typeid(static_cast<Polymorphic&>(*d));
  } catch (const std::bad_typeid&) {
    return 1;
  }
  return 0;
}

// a subscript adds its index to the pointer: no edge
int typeid_subscript_not_sent(Polymorphic* p) {
  try {
    (void)typeid(p[0]);
  } catch (const std::bad_typeid&) {
    return 1;
  }
  return 0;
}

// the pointer that a dynamic_cast returns is null when the cast fails: an edge
int typeid_pointer_dynamic_cast_caught(Polymorphic* p) {
  try {
    (void)typeid(*dynamic_cast<DerivedPolymorphic*>(p));
  } catch (const std::bad_typeid&) {
    return 1;
  }
  return 0;
}
