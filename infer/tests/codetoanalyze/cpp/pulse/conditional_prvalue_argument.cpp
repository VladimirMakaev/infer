/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace conditional_prvalue_argument {

// Copies its value only when it holds one: an empty object leaves [value] unset.
struct Maybe {
  bool engaged;
  int value;
  Maybe() : engaged(false) {}
  explicit Maybe(int v) : engaged(true), value(v) {}
  Maybe(const Maybe& other) : engaged(other.engaged) {
    if (engaged) {
      value = other.value;
    }
  }
  ~Maybe() {}
};

Maybe empty_maybe() { return Maybe(); }
Maybe full_maybe(int v) { return Maybe(v); }

int value_or_zero(Maybe m) { return m.engaged ? m.value : 0; }
int value_of(Maybe m) { return m.value; }

// The selected operand initializes the parameter: nothing reads the unset value.
int conditional_by_value_ok(bool c) {
  return value_or_zero(c ? empty_maybe() : full_maybe(1));
}

int nested_conditional_by_value_ok(bool c, bool d) {
  return value_or_zero(c ? empty_maybe() : d ? full_maybe(1) : empty_maybe());
}

int conditional_value_flows_ok(bool c) {
  if (value_or_zero(c ? full_maybe(1) : full_maybe(2)) == 3) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int conditional_value_flows_bad(bool c) {
  if (value_or_zero(c ? full_maybe(1) : full_maybe(1)) == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// Reading the value of an empty object is still reported.
int conditional_unset_value_bad() { return value_of(true ? empty_maybe() : full_maybe(1)); }

// A trivially copyable class, or one marked trivial_abi, may be passed in a separate object: its
// parameter need not be the object the selected operand constructed.
using Address = __UINTPTR_TYPE__;

struct Located {
  Address constructed_at;
  Located() : constructed_at(reinterpret_cast<Address>(this)) {}
};

bool moved_on_entry(Located value) {
  return value.constructed_at != reinterpret_cast<Address>(&value);
}

int separate_parameter_object_bad(bool c) {
  if (moved_on_entry(c ? Located() : Located())) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct [[clang::trivial_abi]] LocatedWithDestructor {
  Address constructed_at;
  LocatedWithDestructor() : constructed_at(reinterpret_cast<Address>(this)) {}
  ~LocatedWithDestructor() {}
};

bool moved_on_entry_abi(LocatedWithDestructor value) {
  return value.constructed_at != reinterpret_cast<Address>(&value);
}

int trivial_abi_parameter_object_bad(bool c) {
  if (moved_on_entry_abi(c ? LocatedWithDestructor() : LocatedWithDestructor())) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// A user-provided assignment does not stop a class with a defaulted copy from being passed in a
// separate object.
struct LocatedWithAssignment {
  Address constructed_at;
  LocatedWithAssignment() : constructed_at(reinterpret_cast<Address>(this)) {}
  LocatedWithAssignment(const LocatedWithAssignment&) = default;
  LocatedWithAssignment& operator=(const LocatedWithAssignment& other) {
    constructed_at = other.constructed_at;
    return *this;
  }
};

bool moved_on_entry_assignment(LocatedWithAssignment value) {
  return value.constructed_at != reinterpret_cast<Address>(&value);
}

int assignment_only_parameter_object_bad(bool c) {
  if (moved_on_entry_assignment(c ? LocatedWithAssignment() : LocatedWithAssignment())) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

#if __cplusplus >= 201703L
// A class with a user-provided destructor is passed as the object the operand constructed.
struct LocatedInPlace {
  Address constructed_at;
  LocatedInPlace() : constructed_at(reinterpret_cast<Address>(this)) {}
  ~LocatedInPlace() {}
};

bool moved_on_entry_in_place(LocatedInPlace value) {
  return value.constructed_at != reinterpret_cast<Address>(&value);
}

int same_parameter_object_ok(bool c) {
  if (moved_on_entry_in_place(c ? LocatedInPlace() : LocatedInPlace())) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}
#endif

// A temporary that outlives the full-expression through a reference is still reported.
struct Holder {
  int* value;
  explicit Holder(int* v) : value(v) {}
  Holder(const Holder& other) : value(other.value) {}
  ~Holder() { value = nullptr; }
};

const Holder* address_of(const Holder& h) { return &h; }

int escaped_temporary_bad(bool c) {
  int n = 1;
  const Holder* escaped = address_of(c ? Holder(&n) : Holder(&n));
  return *escaped->value;
}

#if __cplusplus >= 201703L
// The selected operand is the parameter object: it is destroyed once, after the call, and the other
// operand is never constructed.
struct Cleanup {
  int* calls;
  explicit Cleanup(int* count) : calls(count) {}
  Cleanup(const Cleanup&) = delete;
  Cleanup(Cleanup&&) = delete;
  ~Cleanup() { ++*calls; }
};

int calls_seen_by_callee(Cleanup c) { return *c.calls; }

int cleanup_once_after_call_ok(bool left_side) {
  int left = 0;
  int right = 0;
  int before = calls_seen_by_callee(left_side ? Cleanup(&left) : Cleanup(&right));
  if (before != 0 || left + right != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int cleanup_after_call_bad(bool left_side) {
  int calls = 0;
  int before = calls_seen_by_callee(left_side ? Cleanup(&calls) : Cleanup(&calls));
  if (before == 0 && calls == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}
#endif

} // namespace conditional_prvalue_argument
