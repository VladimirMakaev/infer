/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "empty_user_ctor_guarded.h"

#ifndef EMPTY_CTOR_ACTIVE
#define EMPTY_CTOR_ACTIVE 0
#endif

namespace empty_user_ctor {

struct Owner {
  int value;
};

struct Guard {
  explicit Guard(Owner&) {}
};

int empty_guard_ok(Owner& owner) {
  Guard guard(owner);
  return owner.value;
}

struct Mixed {
  Mixed() = default;
  explicit Mixed(int) {}
};

void mixed_default_bad() { Mixed value; }

void mixed_provided_ok() { Mixed guard(4); }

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

// A default constructor with nothing between its braces, or defaulted, in a
// class with nothing to destroy does nothing in any build: it only builds a
// value.
void later_defaulted_bad() { DefinedLater value; }

// Vector types often give their default constructor an empty body to skip
// initialization.
struct Vector {
  float x;
  float y;
  Vector() {}
  explicit Vector(float s) {
    x = s;
    y = s;
  }
};

void empty_default_value_bad() { Vector unused; }

float empty_default_value_used_ok() {
  Vector used;
  used.x = 1.0f;
  return used.x;
}

int empty_default_value_in_branch_bad(int kind) {
  Vector unused;
  if (kind == 0) {
    return 1;
  }
  return 2;
}

struct EmptyMarker {
  EmptyMarker() {}
};

void empty_default_marker_bad() { EmptyMarker unused; }

// Comments do not count as tokens.
struct Commented {
  float x;
  Commented() { /* left uninitialized */ }
};

void empty_default_commented_bad() { Commented unused; }

int events;

// Markers whose constructor body only the preprocessor empties stay silent in
// both builds: the active one records an event.
struct EventMarker {
  EventMarker() {
#if EMPTY_CTOR_ACTIVE
    events++;
#endif
  }
};

void register_event_ok() { EventMarker mark; }

struct CountEvents {
  static void record() { events++; }
};

template <class Policy>
struct PolicyMarker {
  PolicyMarker() {
#if EMPTY_CTOR_ACTIVE
    Policy::record();
#endif
  }
};

void register_policy_event_ok() { PolicyMarker<CountEvents> mark; }

int record_event() { return ++events; }

// The build can also change an empty constructor through its initializers,
// the members, bases and member typedefs of its class, or the whole class.
struct InitListMarker {
  int payload;
  InitListMarker()
#if EMPTY_CTOR_ACTIVE
      : payload(record_event())
#endif
  {
  }
};

void init_list_marker_ok() { InitListMarker marker; }

struct MemberMarker {
  int payload
#if EMPTY_CTOR_ACTIVE
      = record_event()
#endif
      ;
  MemberMarker() {}
};

void member_marker_ok() { MemberMarker marker; }

struct DefaultedMarker {
  int payload
#if EMPTY_CTOR_ACTIVE
      = record_event()
#endif
      ;
  DefaultedMarker();
};

DefaultedMarker::DefaultedMarker() = default;

void defaulted_marker_ok() { DefaultedMarker marker; }

#if EMPTY_CTOR_ACTIVE
struct SwitchedMarker {
  SwitchedMarker() { events++; }
};
#else
struct SwitchedMarker {
  SwitchedMarker() {}
};
#endif

void switched_marker_ok() { SwitchedMarker marker; }

#if EMPTY_CTOR_ACTIVE
#define MAYBE_RECORD = record_event()
#else
#define MAYBE_RECORD
#endif

struct MacroMemberMarker {
  int payload MAYBE_RECORD;
  MacroMemberMarker() {}
};

void macro_member_marker_ok() { MacroMemberMarker marker; }

struct Recorded {
  int id = record_event();
};

#if EMPTY_CTOR_ACTIVE
typedef Recorded Payload;
#else
typedef int Payload;
#endif

struct AliasMemberMarker {
  Payload payload;
  AliasMemberMarker() {}
};

void alias_member_marker_ok() { AliasMemberMarker marker; }

struct RecordingBase {
  int payload
#if EMPTY_CTOR_ACTIVE
      = record_event()
#endif
      ;
};

struct BaseMarker : RecordingBase {
  BaseMarker() {}
};

void base_marker_ok() { BaseMarker marker; }

// Macros in member function bodies take no part in construction, and an
// include guard is not a build switch.
#define VALUE_SCALE 2.0f

struct ScaledValue {
  float x;
  ScaledValue() {}
  float scaled() const { return x * VALUE_SCALE; }
};

void empty_default_macro_method_bad() { ScaledValue unused; }

void empty_default_guarded_header_bad() { GuardedValue unused; }

// Alternative tokens for the braces count like the ordinary ones.
struct DigraphValue {
  float x;
  DigraphValue() <% %>
};

void empty_default_digraph_bad() { DigraphValue unused; }

int destroyed;

// On a normal return, the destructor call reads the guard.
struct CountedGuard {
  CountedGuard() {}
  ~CountedGuard() { destroyed++; }
};

void empty_default_destructor_ok() { CountedGuard guard; }

[[noreturn]] void fail() { throw 0; }

// When an exception unwinds, the destructors still run, but no destructor call
// reads the guards: they keep the exemption because their class has a
// non-trivial destructor, of its own, of a base or of a member.
void unwind_destructor_ok() {
  CountedGuard guard;
  fail();
}

struct CountedBase {
  ~CountedBase() { destroyed++; }
};

struct InheritedCleanup : CountedBase {
  InheritedCleanup() {}
};

void unwind_base_destructor_ok() {
  InheritedCleanup guard;
  fail();
}

struct MemberCleanup {
  CountedBase member;
  MemberCleanup() {}
};

void unwind_member_destructor_ok() {
  MemberCleanup guard;
  fail();
}

// A constructor with a parameter keeps the exemption even when the call uses
// the parameter's default argument.
struct OptionalOwnerGuard {
  explicit OptionalOwnerGuard(Owner* = nullptr) {}
};

void defaulted_parameter_guard_ok() { OptionalOwnerGuard guard; }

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

void trivial_base_ok(Owner& owner) { EmptyBase guard(owner); }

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

} // namespace empty_user_ctor
