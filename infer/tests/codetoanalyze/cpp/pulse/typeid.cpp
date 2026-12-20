/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <typeinfo>
#include <vector>

namespace typeid_tests {

struct Plain {
  int value;
};

struct Polymorphic {
  virtual ~Polymorphic() = default;
  int value;
};

// Polymorphism inherited from a base also makes typeid read the object.
struct Derived : Polymorphic {};

Polymorphic& polymorphic_reference();

// typeid of a glvalue of polymorphic class type returns a descriptor, which is never null.
void reference_descriptor_not_null_ok(Polymorphic& object) {
  if (&typeid(object) == nullptr) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void local_descriptor_not_null_ok() {
  Derived object;
  if (&typeid(object) == nullptr) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void call_result_descriptor_not_null_ok() {
  if (&typeid(polymorphic_reference()) == nullptr) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void conditional_descriptor_not_null_ok(bool c, Polymorphic& left, Derived& right) {
  if (&typeid(c ? left : right) == nullptr) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

int* storage_of(Polymorphic& object, int* storage) {
  return &typeid(object) != nullptr ? storage : nullptr;
}

void write_storage_of_ok(Polymorphic& object) {
  int value = 0;
  *storage_of(object, &value) = 1;
}

// typeid tests a pointer it is applied through with unary * for null, throwing std::bad_typeid
// instead: the descriptor is not null when the pointer is known not to be null.
void checked_pointer_descriptor_not_null_ok(Polymorphic* object) {
  if (object == nullptr) {
    return;
  }
  if (&typeid(*object) == nullptr) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

// std::bad_typeid is not modelled: nothing is assumed when the pointer may be null.
void FP_unchecked_pointer_descriptor_not_null_ok(Polymorphic* object) {
  if (&typeid(*object) == nullptr) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

// typeid reads the dynamic type of the object.
void deleted_operand_bad() {
  Polymorphic* object = new Polymorphic();
  delete object;
  (void)typeid(*object);
}

void deleted_reference_operand_bad() {
  Polymorphic* object = new Derived();
  Polymorphic& reference = *object;
  delete object;
  (void)typeid(reference);
}

// Reserving at most the capacity keeps the elements where they are: only an object known to be gone
// is reported, not an element the vector model says may have moved, and the path goes on.
void element_after_reserved_capacity_then_null_write_bad() {
  std::vector<Polymorphic> objects(2);
  Polymorphic& object = objects[0];
  objects.reserve(objects.capacity());
  (void)typeid(object);
  int* null_pointer = nullptr;
  *null_pointer = 1;
}

void element_after_reserved_size_ok() {
  std::vector<Polymorphic> objects(2);
  Polymorphic& object = objects[0];
  objects.reserve(objects.size());
  (void)typeid(object);
}

void element_after_reserved_zero_ok(std::vector<Polymorphic>& objects) {
  if (objects.empty()) {
    return;
  }
  Polymorphic& object = objects[0];
  objects.reserve(0);
  (void)typeid(object);
}

// Nothing is required of the object in callers.
void read_dynamic_type(Polymorphic& object) { (void)typeid(object); }

void element_after_reserved_capacity_in_callee_ok() {
  std::vector<Polymorphic> objects(2);
  Polymorphic& object = objects[0];
  objects.reserve(objects.capacity());
  read_dynamic_type(object);
}

void FN_deleted_object_in_callee_bad() {
  Polymorphic* object = new Polymorphic();
  delete object;
  read_dynamic_type(*object);
}

// Only a glvalue reached through a pointer is tested for null: a null reference is an invalid
// access.
void null_reference_operand_bad() {
  Polymorphic* object = nullptr;
  Polymorphic& reference = *object;
  (void)typeid(reference);
}

// A comparison to null is only an assumption of the path, not reported: the descriptor of
// typeid(int) is not modelled, so the analysis does not know that it is not null.
void descriptor_compared_to_null_ok() {
  const std::type_info& descriptor = typeid(int);
  if (&descriptor == nullptr) {
    (void)typeid(descriptor);
  }
}

Polymorphic* unknown_polymorphic_pointer();
int* unknown_int_pointer();

bool is_null(const Polymorphic* object) { return object == nullptr; }

bool is_null_int(const int* pointer) { return pointer == nullptr; }

// A reference that only a callee compared to null is not reported, even after another constant 0
// on the path: the path goes on, and the null write is reported in the caller.
void zero_then_typeid_of_callee_compared_null(Polymorphic* object) {
  int count = 0;
  (void)count;
  if (is_null(object)) {
    Polymorphic& reference = *object;
    (void)typeid(reference);
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void call_zero_then_typeid_of_callee_compared_null_bad() {
  Polymorphic* object = unknown_polymorphic_pointer();
  if (is_null(object)) {
    zero_then_typeid_of_callee_compared_null(object);
  }
}

void typeid_of_callee_compared_null(Polymorphic* object) {
  if (is_null(object)) {
    Polymorphic& reference = *object;
    (void)typeid(reference);
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void call_typeid_of_callee_compared_null_bad() {
  Polymorphic* object = unknown_polymorphic_pointer();
  if (is_null(object)) {
    typeid_of_callee_compared_null(object);
  }
}

// typeid adds no null constant to the path: a later write through a pointer that a callee compared
// to null is not an access to a known null, and the use after delete that follows is reported.
void typeid_then_use_after_delete_bad(Polymorphic& object) {
  (void)typeid(object);
  int* pointer = unknown_int_pointer();
  int* deleted = new int(1);
  if (is_null_int(pointer)) {
    *pointer = 1;
    delete deleted;
    *deleted = 2;
  } else {
    delete deleted;
  }
}

// A null pointer is not accessed, wherever it is in the operand.
void null_pointer_operand_ok() {
  Polymorphic* object = nullptr;
  (void)typeid(*object);
}

void null_inherited_pointer_operand_ok() {
  Derived* object = nullptr;
  (void)typeid(*object);
}

void null_extension_operand_ok() {
  Polymorphic* object = nullptr;
  (void)typeid(__extension__ * object);
}

void null_comma_operand_ok() {
  Polymorphic* object = nullptr;
  (void)typeid(((void)0, *object));
}

void null_conditional_operand_ok(bool c) {
  Polymorphic* object = nullptr;
  (void)typeid(c ? *object : *object);
}

void null_cast_operand_ok() {
  Derived* object = nullptr;
  (void)typeid(static_cast<Polymorphic&>(*object));
}

#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wc11-extensions"
void null_generic_operand_ok() {
  Polymorphic* object = nullptr;
  (void)typeid(_Generic(0, int: *object));
}
#pragma clang diagnostic pop

// A descriptor that may not have been assigned because typeid threw keeps the value it had.
void descriptor_unassigned_after_catch_bad() {
  Polymorphic* object = nullptr;
  const std::type_info* descriptor = nullptr;
  try {
    descriptor = &typeid(*object);
  } catch (const std::bad_typeid&) {
  }
  if (descriptor == nullptr) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

const std::type_info& dynamic_type(Polymorphic* object) { return typeid(*object); }

void descriptor_unassigned_after_caller_catch_bad() {
  const std::type_info* descriptor = nullptr;
  try {
    descriptor = &dynamic_type(nullptr);
  } catch (const std::bad_typeid&) {
  }
  if (descriptor == nullptr) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void name_unassigned_after_catch_bad() {
  Polymorphic* object = nullptr;
  const char* name = nullptr;
  try {
    name = typeid(*object).name();
  } catch (const std::bad_typeid&) {
  }
  if (name == nullptr) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

// No handler receives std::bad_typeid, or an exception raised earlier in the operand.
Polymorphic polymorphic_object;

void FN_null_write_in_bad_typeid_handler_bad() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (const std::bad_typeid&) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void dynamic_cast_in_comma_prefix_ok() {
  Polymorphic* object = nullptr;
  int* null_pointer = nullptr;
  try {
    (void)typeid(((void)dynamic_cast<Derived&>(polymorphic_object), *object));
  } catch (const std::bad_typeid&) {
    *null_pointer = 1;
  } catch (const std::bad_cast&) {
  }
}

void null_write_after_bad_cast_handler_bad() {
  Polymorphic* object = nullptr;
  int* null_pointer = nullptr;
  try {
    (void)typeid(((void)dynamic_cast<Derived&>(polymorphic_object), *object));
  } catch (const std::bad_typeid&) {
    return;
  } catch (const std::bad_cast&) {
  }
  *null_pointer = 1;
}

// Descriptors of the same type or object may be the same object.
void same_type_descriptor_address_bad() {
  if (&typeid(int) == &typeid(int)) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void same_reference_descriptor_address_bad(Polymorphic& object) {
  if (&typeid(object) == &typeid(object)) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void same_local_descriptor_address_bad() {
  Derived object;
  if (&typeid(object) == &typeid(object)) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void same_pointer_descriptor_address_bad(Polymorphic* object) {
  if (object != nullptr && &typeid(*object) == &typeid(*object)) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

// Reading the operand adds no state: the five branches leave 32 paths, all reaching the write.
void checked_pointer_keeps_disjunct_budget_bad(
    Polymorphic* object, int c0, int c1, int c2, int c3, int c4) {
  if (object == nullptr) {
    return;
  }
  int x = 0;
  if (c0) {
    x += 1;
  }
  if (c1) {
    x += 2;
  }
  if (c2) {
    x += 4;
  }
  if (c3) {
    x += 8;
  }
  if (c4) {
    x += 16;
  }
  (void)typeid(*object);
  if (x == 1) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

// typeid passes an operand it does not evaluate as it did before.
void FP_unevaluated_operand_side_effect_ok() {
  int count = 0;
  (void)typeid(++count);
  if (count != 0) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void null_plain_pointer_operand_ok() {
  Plain* object = nullptr;
  (void)typeid(*object);
}

void real_null_dereference_after_typeid_bad(Polymorphic& object) {
  (void)typeid(object).name();
  int* null_pointer = nullptr;
  *null_pointer = 1;
}

} // namespace typeid_tests
