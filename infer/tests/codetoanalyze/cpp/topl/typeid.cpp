/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <typeinfo>

void forbidden();

struct Polymorphic {
  virtual ~Polymorphic() = default;
};

// Each typeid expression is one call to __cxx_typeid, whether its operand is evaluated or not.
void local_operand_bad() {
  Polymorphic object;
  (void)typeid(object);
  forbidden();
}

void reference_operand_bad(Polymorphic& object) {
  (void)typeid(object);
  forbidden();
}

void unchecked_pointer_operand_bad(Polymorphic* object) {
  (void)typeid(*object);
  forbidden();
}

void checked_pointer_operand_bad(Polymorphic* object) {
  if (object != nullptr) {
    (void)typeid(*object);
    forbidden();
  }
}

void type_operand_bad() {
  (void)typeid(int);
  forbidden();
}

void two_typeids_ok(Polymorphic& object) {
  (void)typeid(object);
  (void)typeid(object);
  forbidden();
}
