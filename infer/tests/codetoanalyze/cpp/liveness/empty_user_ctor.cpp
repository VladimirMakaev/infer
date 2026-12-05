/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#ifndef EMPTY_CTOR_ACTIVE
#define EMPTY_CTOR_ACTIVE 0
#endif

namespace empty_user_ctor {

// An empty user-provided constructor can be a guard whose lifetime work preprocessing removed, as a
// lock compiled out in some builds. Its unused object is not reported when code was compiled out at
// the constructor itself and the constructor binds another object through a pointer or reference
// parameter, or the object holds no data. The FP_ cases are guards with nothing compiled out at
// their constructor: they cannot be told apart from values.

struct Owner {
  int value;
};

struct Guard {
  explicit Guard(Owner&) {}
};

int FP_empty_guard_ok(Owner& owner) {
  Guard guard(owner);
  return owner.value;
}

struct Mixed {
  Mixed() = default;
  explicit Mixed(int) {}
};

void mixed_default_bad() { Mixed value; }

void FP_mixed_provided_ok() { Mixed guard(4); }

struct ImplicitEmpty {};

void implicit_empty_bad() { ImplicitEmpty value; }

struct Defaulted {
  Defaulted() = default;
};

void first_defaulted_bad() { Defaulted value; }

struct DefinedLater {
  DefinedLater();
};

DefinedLater::DefinedLater() = default;

void FP_later_defaulted_ok() { DefinedLater guard; }

struct Value {
  int value;
  explicit Value(int n) : value(n) {}
};

void member_initializer_bad(int n) { Value value(n); }

struct DefaultMember {
  int value = 42;
  explicit DefaultMember(Owner&) {}
};

void default_member_initializer_bad(Owner& owner) { DefaultMember value(owner); }

struct ValueBase {
  int value;
  ValueBase() : value(42) {}
};

struct InitializedBase : ValueBase {
  explicit InitializedBase(Owner&) {}
};

void base_initializer_bad(Owner& owner) { InitializedBase value(owner); }

struct TrivialBase {};

struct EmptyBase : TrivialBase {
  explicit EmptyBase(Owner&) {}
};

void FP_trivial_base_ok(Owner& owner) { EmptyBase guard(owner); }

struct PlainMember {
  int value;
};

struct ZeroMember {
  PlainMember member;
  explicit ZeroMember(Owner&) : member() {}
};

void zero_member_initializer_bad(Owner& owner) { ZeroMember value(owner); }

struct Copy {
  Copy(const Copy&) {}
};

// Copy and move diagnostics remain value diagnostics even for empty bodies.
void explicit_copy_bad(const Copy& source) { Copy value(source); }

struct Move {
  Move(Move&&) {}
};

void explicit_move_bad(Move& source) { Move value(static_cast<Move&&>(source)); }

struct CopyWithDefault {
  CopyWithDefault(const CopyWithDefault&, int = 0) {}
};

void copy_with_default_bad(const CopyWithDefault& source) { CopyWithDefault value(source); }

struct NullStatement {
  explicit NullStatement(Owner&) { ; }
};

void null_statement_bad(Owner& owner) { NullStatement value(owner); }

struct ConditionalGuard {
  int value;
  explicit ConditionalGuard(Owner&) {
#if EMPTY_CTOR_ACTIVE
    value = 42;
#endif
  }
};

#if EMPTY_CTOR_ACTIVE
void conditional_guard_bad(Owner& owner) { ConditionalGuard value(owner); }
#else
void conditional_guard_ok(Owner& owner) { ConditionalGuard guard(owner); }
#endif

struct Cleanup {
  ~Cleanup() {}
};

void destructor_ok() { Cleanup guard; }

struct NestedCleanup {
  Cleanup member;
};

void member_destructor_ok() { NestedCleanup guard; }

int dead_scalar_bad(int n) {
  int scaled = n * 2;
  return 0;
}

int overwritten_scalar_bad(int n) {
  int value = n * 3;
  value = n + 4;
  return value;
}

// The baseline does not report a guard's overwritten assignment: its calls
// read the receiver. Pin that behavior rather than claiming a retained issue.
int overwritten_guard_ok(int n) {
  Value guard(n * 2);
  guard = Value(n + 4);
  return guard.value;
}

void overwritten_empty_guard_ok(Owner& owner) {
  Guard guard(owner);
  guard = Guard(owner);
}

// An empty default constructor of a plain value type takes nothing to hold and the type has no
// user-provided destructor to run, so the object cannot act as a guard: an unused declaration of
// it is a dead store.
struct EmptyDefaultValue {
  float x;
  float y;
  float z;
  float w;
  EmptyDefaultValue() {}
};

void empty_default_value_unused_bad() { EmptyDefaultValue sph; }

struct EmptyDefaultWithCleanup {
  EmptyDefaultWithCleanup() {}
  ~EmptyDefaultWithCleanup() {}
};

void empty_default_with_destructor_ok() { EmptyDefaultWithCleanup guard; }


// Code was compiled out at these constructors: each lies in a conditional block with a skipped
// branch.
struct ConditionalClassGuard {
#if EMPTY_CTOR_ACTIVE
  Owner* owner;
  explicit ConditionalClassGuard(Owner& guarded) : owner(&guarded) { guarded.value++; }
#else
  explicit ConditionalClassGuard(Owner&) {}
#endif
};

void conditional_class_guard_ok(Owner& owner) { ConditionalClassGuard guard(owner); }

struct ConditionalPointerGuard {
  int depth;
#if EMPTY_CTOR_ACTIVE
  explicit ConditionalPointerGuard(Owner* owner) : depth(owner->value) {}
#else
  explicit ConditionalPointerGuard(Owner*) {}
#endif
};

void conditional_pointer_guard_ok(Owner& owner) { ConditionalPointerGuard guard(&owner); }

int counted_constructions;

struct ConditionalStatelessGuard {
#if EMPTY_CTOR_ACTIVE
  ConditionalStatelessGuard() { counted_constructions++; }
#else
  ConditionalStatelessGuard() {}
#endif
};

void conditional_stateless_guard_ok() { ConditionalStatelessGuard guard; }

struct OutOfLineGuard {
  explicit OutOfLineGuard(Owner&);
};

#if EMPTY_CTOR_ACTIVE
OutOfLineGuard::OutOfLineGuard(Owner& owner) { owner.value++; }
#else
OutOfLineGuard::OutOfLineGuard(Owner&) {}
#endif

void conditional_out_of_line_guard_ok(Owner& owner) { OutOfLineGuard guard(owner); }

// Code was compiled out at these constructors too, but they take nothing to hold and their objects
// hold data: they build values.
struct NoInit {};

struct TaggedValue {
  int data;
#if EMPTY_CTOR_ACTIVE
  explicit TaggedValue(const NoInit&) : data(0) {}
#else
  explicit TaggedValue(const NoInit&) {}
#endif
};

void reference_tag_bad() { TaggedValue value(NoInit{}); }

struct PointerValue {
  int data;
#if EMPTY_CTOR_ACTIVE
  explicit PointerValue(const double* source = nullptr) : data(source ? 1 : 0) {}
#else
  explicit PointerValue(const double* = nullptr) {}
#endif
};

void default_null_pointer_bad() { PointerValue value; }

void callback() {}

struct CallbackValue {
  int data;
#if EMPTY_CTOR_ACTIVE
  explicit CallbackValue(void (*f)()) : data(0) { f(); }
#else
  explicit CallbackValue(void (*)()) {}
#endif
};

void function_pointer_bad() { CallbackValue value(callback); }

// A polymorphic object holds its virtual table pointer.
struct PolymorphicValue {
#if EMPTY_CTOR_ACTIVE
  PolymorphicValue() { counted_constructions++; }
#else
  PolymorphicValue() {}
#endif
  virtual int get() const { return 5; }
};

void polymorphic_value_bad() { PolymorphicValue value; }

struct Sized {
  int size;
#if EMPTY_CTOR_ACTIVE
  explicit Sized(int size) : size(size) {}
#else
  explicit Sized(int) {}
#endif
};

void scalar_argument_value_bad() { Sized value(3); }

struct Tagged {
  float x;
#if EMPTY_CTOR_ACTIVE
  explicit Tagged(NoInit) : x(0) {}
#else
  explicit Tagged(NoInit) {}
#endif
};

void tag_argument_value_bad() { Tagged value(NoInit{}); }

struct StateBase {
  int value;
};

struct InheritedState : StateBase {
#if EMPTY_CTOR_ACTIVE
  InheritedState() { value = 0; }
#else
  InheritedState() {}
#endif
};

void inherited_state_default_bad() { InheritedState value; }

struct DefinedLaterValue {
  float x;
  DefinedLaterValue();
};

#if EMPTY_CTOR_ACTIVE
DefinedLaterValue::DefinedLaterValue() : x(0) {}
#else
DefinedLaterValue::DefinedLaterValue() {}
#endif

void out_of_line_default_value_bad() { DefinedLaterValue value; }

struct ConditionalValue {
  float x;
  ConditionalValue() {
#if EMPTY_CTOR_ACTIVE
    x = 0;
#endif
  }
};

void conditional_value_bad() { ConditionalValue value; }

// A guard taking no argument that holds data cannot be told apart from such a value when
// preprocessing removed its work and it has no destructor.
struct CountedGuard {
  int depth;
  CountedGuard() {
#if EMPTY_CTOR_ACTIVE
    counted_constructions++;
#endif
  }
};

void FP_stateful_default_guard_ok() { CountedGuard guard; }

// The include guard of a header is skipped when the header is included again, which is not code
// compiled out at the constructor of its first inclusion.
#include "empty_user_ctor_twice.h"
#include "empty_user_ctor_twice.h"

void FP_twice_included_guard_ok(Owner& owner) { TwiceIncludedGuard guard(owner); }

} // namespace empty_user_ctor
