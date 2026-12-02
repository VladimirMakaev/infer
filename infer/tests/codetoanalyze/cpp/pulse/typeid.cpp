/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <typeinfo>

namespace typeid_tests {

struct Plain {
  int value;
};

struct Polymorphic {
  virtual ~Polymorphic() = default;
};

// Polymorphism inherited from a base also requires evaluating the operand.
struct Derived : Polymorphic {};

void null_polymorphic_operand_bad() {
  Polymorphic* object = nullptr;
  (void)typeid(*object);
}

void null_inherited_polymorphic_operand_bad() {
  Derived* object = nullptr;
  (void)typeid(*object);
}

void null_nonpolymorphic_operand_ok() {
  Plain* object = nullptr;
  (void)typeid(*object); // Unevaluated: this does not dereference object.
}

void scalar_operand_side_effect_is_unevaluated_ok() {
  int count = 0;
  (void)typeid(++count);
  if (count != 0) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void typed_descriptor_name_ok() {
  Polymorphic object;
  const char* name = typeid(object).name();
  (void)*name;
}

void type_operand_name_ok() {
  const char* name = typeid(Plain).name();
  (void)*name;
}

void descriptor_compares_equal_to_itself_ok() {
  const std::type_info& descriptor = typeid(Plain);
  if (!(descriptor == descriptor)) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void opaque_type_identity_equal_bad(const std::type_info& left,
                                    const std::type_info& right) {
  if (left == right) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void opaque_type_identity_unequal_bad(const std::type_info& left,
                                      const std::type_info& right) {
  if (!(left == right)) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void real_null_dereference_after_typeid_bad() {
  (void)typeid(Plain).name();
  int* null_pointer = nullptr;
  *null_pointer = 1;
}

} // namespace typeid_tests
