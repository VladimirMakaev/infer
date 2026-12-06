/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <exception>
#include <stdexcept>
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

// A polymorphic glvalue reached through a null pointer throws std::bad_typeid: the pointer is
// not accessed.
void null_polymorphic_operand_throws_ok() {
  Polymorphic* object = nullptr;
  (void)typeid(*object);
}

void caught_bad_typeid_ok() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (const std::bad_typeid&) {
    return;
  }
}

void null_write_after_handled_bad_typeid_bad() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (const std::bad_typeid&) {
  }
  int* null_pointer = nullptr;
  *null_pointer = 1;
}

void null_write_in_bad_typeid_handler_bad() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (const std::bad_typeid&) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void inherited_polymorphic_operand_throws_bad() {
  Derived* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (const std::bad_typeid&) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void catch_all_handler_reached_bad() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (...) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

// A handler for another type does not catch std::bad_typeid.
void unrelated_handler_not_reached_ok() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (int) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void outer_handler_reached_past_unrelated_inner_bad() {
  Polymorphic* object = nullptr;
  try {
    try {
      (void)typeid(*object);
    } catch (int) {
    }
  } catch (const std::exception&) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

// Every handler of a try receives an exception whatever type it catches, so std::bad_typeid is
// received only by a try with a single handler that catches it.
void unrelated_first_handler_ok() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (int) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  } catch (const std::exception&) {
  }
}

void specific_handler_before_catch_all_ok(Polymorphic* object) {
  try {
    (void)typeid(*object);
  } catch (const std::runtime_error&) {
    int* null_pointer = nullptr;
    *null_pointer = 1; // typeid does not throw std::runtime_error
  } catch (...) {
  }
}

void FN_bad_typeid_handler_among_several_bad() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (int) {
  } catch (const std::bad_typeid&) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

// A handler is not part of the body of the try around it, so a typeid there does not reach the
// outer handler.
void FN_typeid_in_handler_reaches_outer_handler_bad(Polymorphic* first) {
  Polymorphic* second = nullptr;
  try {
    try {
      (void)typeid(*first);
    } catch (const std::bad_typeid&) {
      (void)typeid(*second);
    }
  } catch (...) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

// A typeid whose exception no handler receives adds no state: the five branches leave 32 paths,
// and a state for the exception would take a disjunct from the paths that continue, losing the
// null write on some of them.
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

// The subscript is evaluated as an access of the null pointer before typeid can throw.
void FP_null_subscript_operand_throws_ok() {
  Polymorphic* objects = nullptr;
  try {
    (void)typeid(objects[0]);
  } catch (const std::bad_typeid&) {
  }
}

// An unevaluated operand cannot throw.
void nonpolymorphic_operand_does_not_throw_ok() {
  Plain* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (const std::bad_typeid&) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

const std::type_info& dynamic_type(Polymorphic* object) { return typeid(*object); }

// An exception thrown in a callee does not reach the caller's handler: the null path just ends.
void FN_callee_bad_typeid_reaches_handler_bad() {
  try {
    (void)dynamic_type(nullptr);
  } catch (const std::bad_typeid&) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

void valid_object_does_not_throw_ok() {
  Polymorphic object;
  try {
    (void)dynamic_type(&object);
  } catch (const std::bad_typeid&) {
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
// class once; a walk along every path would take 2^20 steps for each typeid expression below.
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
