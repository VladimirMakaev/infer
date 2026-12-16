/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <exception>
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

// A polymorphic glvalue reached through a null pointer throws std::bad_typeid instead of being
// accessed: the pointer is not dereferenced.
void null_polymorphic_operand_ok() {
  Polymorphic* object = nullptr;
  (void)typeid(*object);
}

void null_inherited_polymorphic_operand_ok() {
  Derived* object = nullptr;
  (void)typeid(*object);
}

// __extension__ leaves its operand as it is: the glvalue is still reached through the pointer.
void null_extension_operand_ok() {
  Polymorphic* object = nullptr;
  (void)typeid(__extension__ *object);
}

// The exception is not modelled: the path goes on after the typeid, as it does natively after an
// empty handler.
void null_write_after_handled_bad_typeid_bad() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (const std::bad_typeid&) {
  }
  int* null_pointer = nullptr;
  *null_pointer = 1;
}

// No handler receives the exception.
void FN_null_write_in_bad_typeid_handler_bad() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (const std::bad_typeid&) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
    return;
  }
}

// The same holds when the typeid is in a callee.
const std::type_info& dynamic_type(Polymorphic* object) { return typeid(*object); }

void null_write_after_caller_catch_bad() {
  try {
    (void)dynamic_type(nullptr);
  } catch (const std::bad_typeid&) {
  }
  int* null_pointer = nullptr;
  *null_pointer = 1;
}

// Nothing is concluded about the result of a typeid that may throw: the handler is reached
// without the assignment, and the destination keeps its value.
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

// A pointer that may be null keeps its null case and adds no state: the five branches leave 32
// paths, and a state of its own for the null case would take a disjunct from the others, losing
// the null write on some of them.
void unchecked_pointer_keeps_disjunct_budget_bad(
    Polymorphic* object, int c0, int c1, int c2, int c3, int c4) {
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

// An evaluated operand that is not null is still accessed.
void deleted_polymorphic_operand_bad() {
  Polymorphic* object = new Polymorphic();
  delete object;
  (void)typeid(*object);
}

// Only a glvalue reached through a pointer throws: a null reference is an invalid access.
void null_polymorphic_reference_operand_bad() {
  Polymorphic* object = nullptr;
  Polymorphic& reference = *object;
  (void)typeid(reference);
}

struct Holder {
  Polymorphic* object;
};

// typeid tests only the pointer the glvalue is reached through: reading that pointer from a null
// holder is a null dereference before typeid can throw.
void null_holder_read_in_operand_bad() {
  Holder* holder = nullptr;
  (void)typeid(*holder->object);
}

// The subscript is evaluated as an access of the null pointer before typeid can throw.
void FP_null_subscript_operand_throws_ok() {
  Polymorphic* objects = nullptr;
  try {
    (void)typeid(objects[0]);
  } catch (const std::bad_typeid&) {
  }
}

// typeid does not evaluate an operand that is not a glvalue of polymorphic class type.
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

using PlainAlias = Plain;

void nonpolymorphic_alias_operand_is_unevaluated_ok(PlainAlias& object) {
  int count = 0;
  (void)typeid((++count, object));
  if (count != 0) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void polymorphic_prvalue_operand_is_unevaluated_ok() {
  int count = 0;
  (void)typeid((++count, Polymorphic()));
  if (count != 0) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

// Whether the operand is evaluated does not depend on how deep the hierarchy is.
template <int N>
struct Chain : Chain<N - 1> {};
template <>
struct Chain<0> {};

template <int N>
struct PolymorphicChain : PolymorphicChain<N - 1> {};
template <>
struct PolymorphicChain<0> {
  virtual ~PolymorphicChain() = default;
};

void deep_nonpolymorphic_operand_is_unevaluated_ok(Chain<80>& object) {
  int count = 0;
  (void)typeid((++count, object));
  if (count != 0) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void deep_polymorphic_operand_is_evaluated_bad(PolymorphicChain<80>& object) {
  int count = 0;
  (void)typeid((++count, object));
  if (count != 0) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

// Each level derives virtually from both classes of the previous level, so Left<20> has 2^20
// paths to its root but only 42 classes. Deciding whether an operand is evaluated visits each
// class once; a walk along every path would take 2^20 steps for each typeid below.
template <int N>
struct Left;
template <int N>
struct Right;
template <>
struct Left<0> {};
template <>
struct Right<0> {};
template <int N>
struct Left : virtual Left<N - 1>, virtual Right<N - 1> {};
template <int N>
struct Right : virtual Left<N - 1>, virtual Right<N - 1> {};

#define TYPEID_4(e) \
  (void)typeid(e);  \
  (void)typeid(e);  \
  (void)typeid(e);  \
  (void)typeid(e)
#define TYPEID_16(e) \
  TYPEID_4(e);       \
  TYPEID_4(e);       \
  TYPEID_4(e);       \
  TYPEID_4(e)

void shared_bases_operands_are_unevaluated_ok(Left<20>& object) {
  int count = 0;
  TYPEID_16((++count, object));
  TYPEID_16((++count, object));
  TYPEID_16((++count, object));
  TYPEID_16((++count, object));
  if (count != 0) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

// The descriptors of a type, or of the same object, may be the same object.
void same_type_descriptor_address_bad() {
  if (&typeid(int) == &typeid(int)) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void same_object_descriptor_address_bad(Polymorphic& object) {
  if (&typeid(object) == &typeid(object)) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

// Comparing descriptors is not modelled: repeating a comparison gives the same result.
void repeated_comparison_ok(const std::type_info& left, const std::type_info& right) {
  if (left == right && !(left == right)) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void repeated_descriptor_comparison_ok(Polymorphic& left, Polymorphic& right) {
  const std::type_info& left_type = typeid(left);
  const std::type_info& right_type = typeid(right);
  if (left_type == right_type && !(left_type == right_type)) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void feasible_comparison_bad(const std::type_info& left, const std::type_info& right) {
  if (left == right && right == left) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void real_null_dereference_after_typeid_bad() {
  (void)typeid(Plain).name();
  int* null_pointer = nullptr;
  *null_pointer = 1;
}

// Something evaluated before the typeid may throw first, here a failed reference dynamic_cast: no
// handler of std::bad_typeid is reached, and the path past the handler of std::bad_cast goes on.
Polymorphic polymorphic_object;

void dynamic_cast_in_comma_prefix_ok() {
  Polymorphic* object = nullptr;
  int* null_pointer = nullptr;
  try {
    (void)typeid(((void)dynamic_cast<Derived&>(polymorphic_object), *object));
  } catch (const std::bad_typeid&) {
    *null_pointer = 1;
    return;
  } catch (const std::bad_cast&) {
    return;
  }
}

void dynamic_cast_in_condition_ok() {
  Polymorphic* object = nullptr;
  int* null_pointer = nullptr;
  try {
    (void)typeid((&dynamic_cast<Derived&>(polymorphic_object) ? *object : *object));
  } catch (const std::bad_typeid&) {
    *null_pointer = 1;
    return;
  } catch (const std::bad_cast&) {
    return;
  }
}

void dynamic_cast_before_typeid_ok() {
  Polymorphic* object = nullptr;
  int* null_pointer = nullptr;
  try {
    (void)dynamic_cast<Derived&>(polymorphic_object);
    (void)typeid(*object);
  } catch (const std::bad_typeid&) {
    *null_pointer = 1;
    return;
  } catch (const std::bad_cast&) {
    return;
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

} // namespace typeid_tests
