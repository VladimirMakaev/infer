/*
 * Copyright (c) Facebook, Inc. and its affiliates.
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

// A handler receives the exception when it ends in a return and cannot raise, and leaving the try
// body runs nothing.
void null_write_in_bad_typeid_handler_bad() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (const std::bad_typeid&) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
    return;
  }
}

void inherited_polymorphic_operand_throws_bad() {
  Derived* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (const std::bad_typeid&) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
    return;
  }
}

void catch_all_handler_reached_bad() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (...) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
    return;
  }
}

// A handler whose end is reachable joins the other paths again, where the exception would take a
// disjunct from them.
void FN_handler_that_falls_through_bad() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (const std::bad_typeid&) {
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
    return;
  }
}

// Only the first handler that catches std::bad_typeid receives it.
void unrelated_first_handler_ok() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (int) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  } catch (const std::exception&) {
    return;
  }
}

void specific_handler_before_catch_all_ok() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (const std::runtime_error&) {
    int* null_pointer = nullptr;
    *null_pointer = 1; // typeid does not throw std::runtime_error
  } catch (...) {
    return;
  }
}

void bad_typeid_handler_among_several_bad() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (int) {
  } catch (const std::bad_typeid&) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
    return;
  }
}

void null_write_after_handler_among_several_bad() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (int) {
  } catch (const std::bad_typeid&) {
  }
  int* null_pointer = nullptr;
  *null_pointer = 1;
}

// The inner try catches the exception, so the outer handler is not reached.
void inner_handler_among_several_catches_it_ok() {
  Polymorphic* object = nullptr;
  try {
    try {
      (void)typeid(*object);
    } catch (int) {
      return;
    } catch (const std::bad_typeid&) {
      return;
    }
  } catch (...) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
    return;
  }
}

// A typeid in a handler may raise, so that handler does not receive the exception of its own body,
// even though the try around it would receive the exception of the typeid in the handler.
void FN_typeid_in_handler_reaches_outer_handler_bad() {
  Polymorphic* first = nullptr;
  Polymorphic* second = nullptr;
  try {
    try {
      (void)typeid(*first);
    } catch (const std::bad_typeid&) {
      (void)typeid(*second);
      return;
    }
  } catch (...) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
    return;
  }
}

void null_write_after_outer_handler_bad() {
  Polymorphic* object = nullptr;
  try {
    try {
      (void)typeid(*object);
    } catch (const std::bad_typeid&) {
      (void)typeid(*object);
    }
  } catch (const std::bad_typeid&) {
  }
  int* null_pointer = nullptr;
  *null_pointer = 1;
}

// A break leaves the try before the typeid after the loop: its exception is not this handler's.
void typeid_after_break_out_of_try_ok(int n) {
  Polymorphic* object = nullptr;
  for (int i = 0; i < n; i++) {
    try {
      if (i == 3) {
        break;
      }
    } catch (const std::exception&) {
      int* null_pointer = nullptr;
      *null_pointer = 1;
      return;
    }
  }
  (void)typeid(*object);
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

// The same inside a try whose handler would receive the exception: only a pointer known to be null
// throws there.
void caught_pointer_keeps_disjunct_budget_bad(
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
  try {
    (void)typeid(*object);
  } catch (const std::exception&) {
    return;
  }
  if (x == 1) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

struct Holder {
  Polymorphic* object;
};

// typeid tests only the pointer the glvalue is reached through: reading that pointer from a null
// holder is a null dereference before typeid can throw, even when a handler would catch it.
void null_holder_read_in_operand_bad() {
  Holder* holder = nullptr;
  try {
    (void)typeid(*holder->object);
  } catch (const std::bad_typeid&) {
  }
}

// The pointer an array decays to is never null, so this typeid cannot throw.
void array_element_operand_does_not_throw_ok(int i) {
  Polymorphic objects[2];
  try {
    (void)typeid(objects[i]);
  } catch (...) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
    return;
  }
}

// The address of an array element is not null, even when Pulse cannot tell once the array is no
// longer used: a pointer that may be null does not throw here.
void array_element_pointer_operand_ok(int i) {
  Polymorphic objects[2];
  Polymorphic* object = &objects[i];
  try {
    (void)typeid(*object);
  } catch (...) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
    return;
  }
}

void bounded_array_element_pointer_operand_ok(unsigned i) {
  Polymorphic objects[2];
  Polymorphic* object = &objects[i & 1u];
  try {
    (void)typeid(*object);
  } catch (...) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
    return;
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

// An exception thrown in a callee does not reach the caller's handler: the callee's null path goes
// on as if typeid had returned.
void FN_callee_bad_typeid_reaches_handler_bad() {
  try {
    (void)dynamic_type(nullptr);
  } catch (const std::bad_typeid&) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
  }
}

// The caller's handler does catch it, and the code after the handler runs.
void null_write_after_caller_catch_bad() {
  try {
    (void)dynamic_type(nullptr);
  } catch (const std::bad_typeid&) {
  }
  int* null_pointer = nullptr;
  *null_pointer = 1;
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

// __extension__ leaves its operand as it is: the glvalue is still reached through the pointer.
void extension_operand_throws_bad() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(__extension__ *object);
  } catch (const std::bad_typeid&) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
    return;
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

// A handler that never names its exception parameter receives the exception as well.
void handler_not_naming_its_parameter_reached_bad() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(*object);
  } catch (const std::bad_typeid& error) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
    return;
  }
}

// A reference dynamic_cast throws std::bad_cast for a null operand before typeid can throw: the
// handler of std::bad_typeid does not receive anything.
void reference_dynamic_cast_of_null_not_caught_ok() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(dynamic_cast<Derived&>(*object));
  } catch (const std::bad_typeid&) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
    return;
  }
}

// The handler of std::bad_cast receives it, which is not modelled: the path goes on after the try.
void null_write_after_bad_cast_handler_bad() {
  Polymorphic* object = nullptr;
  try {
    try {
      (void)typeid(dynamic_cast<Derived&>(*object));
    } catch (const std::bad_typeid&) {
      return;
    }
  } catch (const std::bad_cast&) {
  }
  int* null_pointer = nullptr;
  *null_pointer = 1;
}

// A pointer dynamic_cast of a null pointer returns a null pointer, so typeid throws.
void pointer_dynamic_cast_of_null_caught_bad() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(*dynamic_cast<Derived*>(object));
  } catch (const std::bad_typeid&) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
    return;
  }
}

// A failed pointer dynamic_cast returns a null pointer too, but Pulse takes the result of a cast to
// be its operand.
void FN_failed_pointer_dynamic_cast_caught_bad() {
  Polymorphic object;
  try {
    (void)typeid(*dynamic_cast<Derived*>(&object));
  } catch (const std::bad_typeid&) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
    return;
  }
}

// A cast that changes only the type keeps the null pointer that typeid tests.
void qualification_cast_of_null_caught_bad() {
  Polymorphic* object = nullptr;
  try {
    (void)typeid(static_cast<const Polymorphic&>(*object));
  } catch (const std::bad_typeid&) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
    return;
  }
}

// The conversion to a base at offset zero keeps the null pointer as well, but a class conversion
// can move the address in general, so no handler receives the exception.
void FN_base_conversion_of_null_caught_bad() {
  Derived* object = nullptr;
  try {
    (void)typeid(static_cast<Polymorphic&>(*object));
  } catch (const std::bad_typeid&) {
    int* null_pointer = nullptr;
    *null_pointer = 1;
    return;
  }
}

} // namespace typeid_tests
