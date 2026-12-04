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

// Limitations: the facts come from the source as this translation unit reads
// it. Another build of the same source can define a class differently through
// a -D macro or a -I directory, which nothing in the text of the class shows.

// A build with -DEMPTY_CTOR_COUNTING_MARKER selects another SelectedMarker,
// whose constructor records an event: the conditional inclusion keeps it
// silent.
#if defined(EMPTY_CTOR_COUNTING_MARKER)
static int selected_events;
struct SelectedMarker {
  SelectedMarker() { selected_events++; }
};
#else
#include "empty_user_ctor_selected.h"
#endif

// A build whose -I path finds another empty_user_ctor_path.h can get a
// PathMarker whose constructor records an event.
#include "empty_user_ctor_path.h"

// Each file including empty_user_ctor_internal.h chooses the type of the
// member of its InternalValue, see empty_user_ctor_internal_other.cpp.
using InternalPayload = float;
#include "empty_user_ctor_internal.h"

void selected_marker_ok() { SelectedMarker marker; }

// Outside the namespace below, whose conditional declarations could hide these
// classes.
void empty_default_guarded_header_bad() { GuardedValue unused; }

void FP_include_path_marker_ok() { PathMarker marker; }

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

// Directive names count as the compiler reads them, line splices removed.
#i\
f EMPTY_CTOR_ACTIVE
struct SplicedMarker {
  SplicedMarker() { events++; }
};
#else
struct SplicedMarker {
  SplicedMarker() {}
};
#endif

void spliced_switch_marker_ok() { SplicedMarker marker; }

// A null directive does not hide the next directive.
#
#if EMPTY_CTOR_ACTIVE
struct NullDirectiveMarker {
  NullDirectiveMarker() { events++; }
};
#else
struct NullDirectiveMarker {
  NullDirectiveMarker() {}
};
#endif

void null_directive_marker_ok() { NullDirectiveMarker marker; }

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

// So can an inclusion inside the class.
struct IncludedMemberMarker {
  IncludedMemberMarker() {}
#include "empty_user_ctor_member.inc"
};

void included_member_marker_ok() { IncludedMemberMarker marker; }

// So can the choice of the type of a member, through a using-declaration, a
// using-directive, a template argument or a constant of a nested class, and
// the choice of the type of the local itself.
namespace inactive_member {
struct Member {};
} // namespace inactive_member

namespace active_member {
struct Member {
  Member() { events++; }
};
} // namespace active_member

#if EMPTY_CTOR_ACTIVE
using active_member::Member;
#else
using inactive_member::Member;
#endif

struct UsingMemberMarker {
  Member member;
  UsingMemberMarker() {}
};

void using_member_marker_ok() { UsingMemberMarker marker; }

namespace inactive_part {
struct Part {};
} // namespace inactive_part

namespace active_part {
struct Part {
  Part() { events++; }
};
} // namespace active_part

namespace directive_choice {
#if EMPTY_CTOR_ACTIVE
using namespace active_part;
#else
using namespace inactive_part;
#endif

struct DirectiveMarker {
  Part part;
  DirectiveMarker() {}
};

void directive_marker_ok() { DirectiveMarker marker; }
} // namespace directive_choice

template <bool Enabled>
struct Slot {};

template <>
struct Slot<true> {
  Slot() { events++; }
};

#if EMPTY_CTOR_ACTIVE
constexpr bool kSlotEnabled = true;
#else
constexpr bool kSlotEnabled = false;
#endif

struct SlotMarker {
  Slot<kSlotEnabled> slot;
  SlotMarker() {}
};

void slot_marker_ok() { SlotMarker marker; }

#if EMPTY_CTOR_ACTIVE
#define EMPTY_CTOR_SLOT_ENABLED true
#else
#define EMPTY_CTOR_SLOT_ENABLED false
#endif

struct NestedSettingsMarker {
  struct Settings {
    static constexpr bool enabled = EMPTY_CTOR_SLOT_ENABLED;
  };
  Slot<Settings::enabled> slot;
  NestedSettingsMarker() {}
};

void nested_settings_marker_ok() { NestedSettingsMarker marker; }

#if EMPTY_CTOR_ACTIVE
typedef active_member::Member LocalChoice;
#else
typedef Vector LocalChoice;
#endif

void local_type_choice_ok() { LocalChoice choice; }

// So can a choice of the class of the local: through a namespace alias, a
// using-directive naming an alias, or a declaration of the same name in a
// nearer scope (and the inclusion of its header, see selected_marker_ok).
namespace idle_value {
struct ChoicePayload {
  float x;
  ChoicePayload() {}
};
} // namespace idle_value

namespace active_value {
struct ChoicePayload {
  ChoicePayload() { events++; }
};
} // namespace active_value

#if EMPTY_CTOR_ACTIVE
namespace value_choice = active_value;
#else
namespace value_choice = idle_value;
#endif
namespace value_selected = value_choice;

void alias_chain_local_ok() { value_selected::ChoicePayload payload; }

namespace directive_alias {
using namespace value_choice;

void directive_alias_local_ok() { ChoicePayload payload; }
} // namespace directive_alias

struct ShadowedValue {
  float x;
  ShadowedValue() {}
};

namespace shadowing {
#if EMPTY_CTOR_ACTIVE
struct ShadowedValue {
  ShadowedValue() { events++; }
};
#endif

void shadowed_local_ok() { ShadowedValue value; }
} // namespace shadowing

// A class found through a using-directive naming its namespace still reports.
namespace plain_values {
struct DirectValue {
  float x;
  DirectValue() {}
};
} // namespace plain_values

namespace directive_user {
using namespace plain_values;

void directive_value_bad() { DirectValue unused; }
} // namespace directive_user

// Macros in member function bodies take no part in construction, and an
// include guard is not a build switch.
#define VALUE_SCALE 2.0f

struct ScaledValue {
  float x;
  ScaledValue() {}
  float scaled() const { return x * VALUE_SCALE; }
};

void empty_default_macro_method_bad() { ScaledValue unused; }

// Alternative tokens for the braces count like the ordinary ones.
struct DigraphValue {
  float x;
  DigraphValue() <% %>
};

void empty_default_digraph_bad() { DigraphValue unused; }

// Members are followed only when written with builtin types, so a member
// written with a typedef keeps the exemption. Here it would be sound: each file
// decides from its own class, a value here and a member recording an event in
// empty_user_ctor_internal_other.cpp.
void FN_internal_header_value_bad() { InternalValue unused; }

// The name of a class in an anonymous namespace of the main file holds the
// name of the file.
namespace {
struct MainFileValue {
  float x;
  MainFileValue() {}
};
} // namespace

void internal_main_file_value_bad() { MainFileValue unused; }

// So does the name of a local class of a function with external linkage.
void local_value_bad() {
  struct LocalValue {
    float x;
    LocalValue() {}
  };
  LocalValue unused;
}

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

// A default constructor of a plain value type takes nothing to hold and the type has nothing to
// destroy, so the object cannot act as a guard: an unused declaration of it is a dead store. The
// guard-shaped controls above and below stay silent.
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

} // namespace empty_user_ctor

// A class named with its namespaces still reports.
void qualified_value_bad() { empty_user_ctor::plain_values::DirectValue unused; }
