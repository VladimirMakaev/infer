/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <new>
#include <optional>
#include <typeinfo>

namespace optional_destroy_in_place {

struct S {
  int x;
  explicit S(int v) : x(v) {}
  ~S() {}
};

int last_seen;

// a destructor that reads the object it destroys
struct R {
  int x;
  explicit R(int v) : x(v) {}
  ~R() { last_seen = x; }
};

struct Poly {
  int x = 0;
  virtual ~Poly() {}
};

struct Derived : Poly {};

// a class-specific placement allocation function, which runs before the initializer and reads the
// object at the address it is given
struct Custom {
  int x;
  explicit Custom(int v) : x(v) {}
  ~Custom() {}
  static void* operator new(std::size_t, void* storage) {
    last_seen = static_cast<Custom*>(storage)->x;
    return storage;
  }
};

// an allocation function whose second argument is read, not used as storage
struct Tracker {
  static void* operator new(std::size_t, void* storage, void* source) {
    last_seen = static_cast<S*>(source)->x;
    return storage;
  }
};

struct Base {
  int base = 0;
};

struct WithVirtualBase : virtual Base {
  ~WithVirtualBase() {}
};

int next_value();

// Destroying the contained object with an explicit destructor call ends its lifetime but leaves
// the optional engaged and its storage in place. Passing that storage, named through the optional
// (operator*, operator->, value()), to the standard placement new builds a new object there: none
// of these programs uses the destroyed object.

int rebuild_through_deref_ok() {
  std::optional<S> o(std::in_place, 1);
  o->~S();
  new (&*o) S(2);
  return o->x;
}

int rebuild_through_arrow_ok() {
  std::optional<S> o(std::in_place, 1);
  o->~S();
  new (o.operator->()) S(2);
  return o->x;
}

int rebuild_through_value_ok() {
  std::optional<S> o(std::in_place, 1);
  o.value().~S();
  new (&o.value()) S(2);
  return o.value().x;
}

int rebuild_through_saved_pointer_ok() {
  std::optional<S> o(std::in_place, 1);
  S* p = &*o;
  o->~S();
  new (p) S(2);
  return o->x;
}

void rebuild(std::optional<S>& o) { new (&*o) S(2); }

int rebuild_in_callee_ok() {
  std::optional<S> o(std::in_place, 1);
  o->~S();
  rebuild(o);
  return o->x;
}

S* storage_of(std::optional<S>& o) { return &*o; }

// The callee only returns the address, and the analysis cannot tell from it that the caller will
// use it as storage, so the callee requires a live object there.
int FP_rebuild_through_callee_ok() {
  std::optional<S> o(std::in_place, 1);
  o->~S();
  new (storage_of(o)) S(2);
  return o->x;
}

int rebuild_from_constant_ok() {
  std::optional<S> o(std::in_place, 1);
  o->~S();
  ::new (o.operator->()) S(2);
  return o->x;
}

int rebuild_from_variable_ok(int v) {
  std::optional<S> o(std::in_place, 1);
  int next = v + 1;
  o->~S();
  new (&*o) S(next);
  return o->x;
}

// The initializer calls a function, which could read the destroyed object, so the accessor still
// requires a live object.
int FP_rebuild_from_call_ok() {
  std::optional<S> o(std::in_place, 1);
  o->~S();
  new (&*o) S(next_value());
  return o->x;
}

// ::new selects the standard placement new rather than the class-specific one.
int global_placement_new_bypasses_class_one_ok() {
  std::optional<Custom> o(std::in_place, 1);
  o->~Custom();
  ::new (o.operator->()) Custom(2);
  return o->x;
}

bool dynamic_cast_live_ok() {
  std::optional<Poly> o(std::in_place);
  return dynamic_cast<Derived*>(o.operator->()) == nullptr;
}

bool typeid_live_ok() {
  std::optional<Poly> o(std::in_place);
  return typeid(*o) == typeid(Poly);
}

bool dynamic_cast_null_ok() {
  Poly* p = nullptr;
  return dynamic_cast<Derived*>(p) == nullptr;
}

int launder_after_rebuild_ok() {
  std::optional<Poly> o(std::in_place);
  o->~Poly();
  new (&*o) Poly();
  return std::launder(o.operator->())->x;
}

// Any other use of the destroyed object before something is built in its place is a use after its
// lifetime, whichever way it reaches the object.

int read_after_destroy_bad() {
  std::optional<S> o(std::in_place, 1);
  o->~S();
  return o->x;
}

int write_after_destroy_bad() {
  std::optional<S> o(std::in_place, 1);
  o->~S();
  o->x = 3;
  return 0;
}

int read_saved_pointer_after_destroy_bad() {
  std::optional<S> o(std::in_place, 1);
  S* p = &*o;
  o->~S();
  int r = p->x;
  new (p) S(2);
  return r;
}

int read_before_rebuild_bad() {
  std::optional<S> o(std::in_place, 1);
  o->~S();
  int r = o->x;
  new (&*o) S(2);
  return r;
}

int read_x(std::optional<S>& o) { return o->x; }

int read_in_callee_after_destroy_bad() {
  std::optional<S> o(std::in_place, 1);
  o->~S();
  return read_x(o);
}

void destroy_twice_bad() {
  std::optional<R> o(std::in_place, 1);
  o->~R();
  o->~R();
}

bool dynamic_cast_after_destroy_bad() {
  std::optional<Poly> o(std::in_place);
  o->~Poly();
  bool r = dynamic_cast<Derived*>(o.operator->()) == nullptr;
  new (&*o) Poly();
  return r;
}

bool typeid_after_destroy_bad() {
  std::optional<Poly> o(std::in_place);
  o->~Poly();
  bool r = typeid(*o) == typeid(Poly);
  new (&*o) Poly();
  return r;
}

bool launder_after_destroy_bad() {
  std::optional<Poly> o(std::in_place);
  o->~Poly();
  bool r = std::launder(o.operator->()) != nullptr;
  new (&*o) Poly();
  return r;
}

bool static_cast_after_destroy_bad() {
  std::optional<Derived> o(std::in_place);
  o->~Derived();
  Poly* p = o.operator->();
  bool r = static_cast<Derived*>(p) != nullptr;
  new (&*o) Derived();
  return r;
}

// Only the standard placement new uses its argument as storage alone, and the initializer runs
// before the new object exists.

int class_placement_new_after_destroy_bad() {
  std::optional<Custom> o(std::in_place, 1);
  o->~Custom();
  new (o.operator->()) Custom(2);
  return o->x;
}

void second_placement_argument_after_destroy_bad() {
  alignas(Tracker) unsigned char buf[sizeof(Tracker)];
  std::optional<S> o(std::in_place, 1);
  o->~S();
  new (buf, o.operator->()) Tracker();
  new (&*o) S(2);
}

void virtual_base_storage_after_destroy_bad() {
  std::optional<WithVirtualBase> o(std::in_place);
  WithVirtualBase* storage = &*o;
  o->~WithVirtualBase();
  ::new (static_cast<Base*>(o.operator->())) Base();
  ::new (storage) WithVirtualBase();
}

int initializer_reads_destroyed_bad() {
  std::optional<S> o(std::in_place, 1);
  o->~S();
  ::new (o.operator->()) S(o->x);
  return o->x;
}

int initializer_reads_through_reference_bad() {
  std::optional<S> o(std::in_place, 1);
  S& r = *o;
  o->~S();
  new (&*o) S(r.x);
  return o->x;
}

// A legal rebuild must not hide a later bug on the same optional.

int empty_after_rebuild_bad() {
  std::optional<S> o(std::in_place, 1);
  o->~S();
  new (&*o) S(2);
  o.reset();
  return o->x;
}

} // namespace optional_destroy_in_place
