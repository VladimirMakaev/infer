/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <utility>

// operator= of std::shared_ptr and std::unique_ptr returns *this: the result of an assignment is
// the object just assigned to, e.g. when it is checked in the same condition that assigns it.
namespace smart_ptr_assign_result {

struct Listener {
  int value;
  bool ready() const { return value > 0; }
};

bool coin();

std::shared_ptr<Listener> make_or_null() {
  if (coin()) {
    return std::make_shared<Listener>();
  }
  return nullptr;
}

std::unique_ptr<Listener> make_unique_or_null() {
  if (coin()) {
    return std::unique_ptr<Listener>(new Listener());
  }
  return nullptr;
}

int assign_lock_in_cond_ne_nullptr_ok(const std::weak_ptr<Listener>& w) {
  std::shared_ptr<Listener> c;
  if ((c = w.lock()) != nullptr && c->ready()) {
    return c->value;
  }
  return 0;
}

int assign_lock_in_cond_bool_ok(const std::weak_ptr<Listener>& w) {
  std::shared_ptr<Listener> c;
  if ((c = w.lock()) && c->ready()) {
    return c->value;
  }
  return 0;
}

struct Owner {
  std::weak_ptr<Listener> listener_;

  int assign_member_lock_in_cond_ok() {
    std::shared_ptr<Listener> c;
    if ((c = listener_.lock()) != nullptr && c->ready()) {
      return c->value;
    }
    return 0;
  }
};

int move_assign_shared_in_cond_ok() {
  std::shared_ptr<Listener> c;
  if ((c = make_or_null()) != nullptr && c->ready()) {
    return c->value;
  }
  return 0;
}

int copy_assign_shared_in_cond_ok() {
  std::shared_ptr<Listener> src = make_or_null();
  std::shared_ptr<Listener> c;
  if ((c = src) != nullptr && c->ready()) {
    return c->value;
  }
  return 0;
}

int move_assign_unique_in_cond_ok() {
  std::unique_ptr<Listener> c;
  if ((c = make_unique_or_null()) != nullptr && c->ready()) {
    return c->value;
  }
  return 0;
}

int assign_unique_to_shared_in_cond_ok() {
  std::shared_ptr<Listener> c;
  if ((c = make_unique_or_null()) != nullptr && c->ready()) {
    return c->value;
  }
  return 0;
}

// The result of an assignment is modelled as an object with the nullness of the left-hand side,
// not as the left-hand side itself: the address of the result is unknown.
int FP_shared_assign_result_is_lhs_ok(const std::weak_ptr<Listener>& w) {
  std::shared_ptr<Listener> c;
  if (&(c = w.lock()) != &c) {
    int* dead = nullptr;
    return *dead;
  }
  return 0;
}

int FP_unique_assign_result_is_lhs_ok() {
  std::unique_ptr<Listener> c;
  if (&(c = make_unique_or_null()) != &c) {
    int* dead = nullptr;
    return *dead;
  }
  return 0;
}

int assign_lock_in_cond_eq_nullptr_bad(const std::weak_ptr<Listener>& w) {
  std::shared_ptr<Listener> c;
  if ((c = w.lock()) == nullptr) {
    return c->value;
  }
  return 0;
}

int deref_shared_assign_result_bad() {
  std::shared_ptr<Listener> c;
  return (c = std::shared_ptr<Listener>())->value;
}

int deref_unique_assign_result_bad() {
  std::unique_ptr<Listener> c;
  return (c = std::unique_ptr<Listener>())->value;
}

int deref_unique_assign_nullptr_result_bad() {
  std::unique_ptr<Listener> c(new Listener());
  return (c = nullptr)->value;
}

int chained_shared_assign_bad() {
  std::shared_ptr<Listener> a = std::make_shared<Listener>();
  std::shared_ptr<Listener> b;
  a = b = std::shared_ptr<Listener>();
  return a->value;
}

// A converting assignment to a pointer to a secondary base stores the address of the base
// subobject, which differs from the address of the derived object: the dereferences below run.
struct Left {
  virtual ~Left() = default;
  int left = 1;
};

struct Base {
  virtual ~Base() = default;
  int base = 2;
};

struct Derived : Left, Base {};

int shared_converting_copy_offset_bad() {
  std::shared_ptr<Derived> p = std::make_shared<Derived>();
  std::shared_ptr<Base> q;
  if (static_cast<void*>((q = p).get()) != static_cast<void*>(p.get())) {
    int* dead = nullptr;
    return *dead;
  }
  return 0;
}

int shared_converting_move_offset_bad() {
  std::shared_ptr<Derived> p = std::make_shared<Derived>();
  void* original = static_cast<void*>(p.get());
  std::shared_ptr<Base> q;
  if (static_cast<void*>((q = std::move(p)).get()) != original) {
    int* dead = nullptr;
    return *dead;
  }
  return 0;
}

int unique_converting_move_offset_bad() {
  std::unique_ptr<Derived> p(new Derived());
  void* original = static_cast<void*>(p.get());
  std::unique_ptr<Base> q;
  if (static_cast<void*>((q = std::move(p)).get()) != original) {
    int* dead = nullptr;
    return *dead;
  }
  return 0;
}

int unique_to_shared_converting_move_offset_bad() {
  std::unique_ptr<Derived> p(new Derived());
  void* original = static_cast<void*>(p.get());
  std::shared_ptr<Base> q;
  if (static_cast<void*>((q = std::move(p)).get()) != original) {
    int* dead = nullptr;
    return *dead;
  }
  return 0;
}

// the same, with the conversion in an earlier assignment and a same-type assignment checked
int shared_copy_after_conversion_bad() {
  std::shared_ptr<Derived> p = std::make_shared<Derived>();
  std::shared_ptr<Base> converted;
  converted = p;
  std::shared_ptr<Base> q;
  if (static_cast<void*>((q = converted).get()) != static_cast<void*>(p.get())) {
    int* dead = nullptr;
    return *dead;
  }
  return 0;
}

int shared_move_after_conversion_bad() {
  std::shared_ptr<Derived> p = std::make_shared<Derived>();
  std::shared_ptr<Base> converted;
  converted = p;
  std::shared_ptr<Base> q;
  if (static_cast<void*>((q = std::move(converted)).get()) != static_cast<void*>(p.get())) {
    int* dead = nullptr;
    return *dead;
  }
  return 0;
}

int unique_move_after_conversion_bad() {
  std::unique_ptr<Derived> p(new Derived());
  void* original = static_cast<void*>(p.get());
  std::unique_ptr<Base> converted;
  converted = std::move(p);
  std::unique_ptr<Base> q;
  if (static_cast<void*>((q = std::move(converted)).get()) != original) {
    int* dead = nullptr;
    return *dead;
  }
  return 0;
}

int unique_to_shared_after_conversion_bad() {
  std::unique_ptr<Derived> p(new Derived());
  void* original = static_cast<void*>(p.get());
  std::unique_ptr<Base> converted;
  converted = std::move(p);
  std::shared_ptr<Base> q;
  if (static_cast<void*>((q = std::move(converted)).get()) != original) {
    int* dead = nullptr;
    return *dead;
  }
  return 0;
}

// a deleter's [pointer] type: the unique pointers below store a [Derived*], converted on assignment
struct DerivedPointerDeleter {
  using pointer = Derived*;
  void operator()(Derived* p) const noexcept { delete p; }
};

struct BasePointerDeleter {
  using pointer = Base*;
  BasePointerDeleter() = default;
  BasePointerDeleter& operator=(DerivedPointerDeleter&&) noexcept { return *this; }
  void operator()(Base* p) const noexcept { delete p; }
};

int unique_deleter_pointer_conversion_bad() {
  std::unique_ptr<Base, DerivedPointerDeleter> p(new Derived());
  void* original = static_cast<void*>(p.get());
  std::unique_ptr<Base, BasePointerDeleter> q;
  if (static_cast<void*>((q = std::move(p)).get()) != original) {
    int* dead = nullptr;
    return *dead;
  }
  return 0;
}

int unique_to_shared_deleter_pointer_conversion_bad() {
  std::unique_ptr<Base, DerivedPointerDeleter> p(new Derived());
  void* original = static_cast<void*>(p.get());
  std::shared_ptr<Base> q;
  if (static_cast<void*>((q = std::move(p)).get()) != original) {
    int* dead = nullptr;
    return *dead;
  }
  return 0;
}

// the move assignment of a class deleter runs after the pointer is moved and may replace it
struct ResetDestinationDeleter {
  std::unique_ptr<Listener, ResetDestinationDeleter>* destination = nullptr;
  bool replenish = false;
  ResetDestinationDeleter() = default;
  ResetDestinationDeleter(ResetDestinationDeleter&&) = default;
  void operator()(Listener* listener) const noexcept { delete listener; }
  ResetDestinationDeleter& operator=(ResetDestinationDeleter&&) noexcept;
};

ResetDestinationDeleter& ResetDestinationDeleter::operator=(
    ResetDestinationDeleter&&) noexcept {
  if (destination) {
    destination->reset(replenish ? new Listener() : nullptr);
  }
  return *this;
}

int deleter_assignment_resets_destination_bad() {
  std::unique_ptr<Listener, ResetDestinationDeleter> p(new Listener());
  std::unique_ptr<Listener, ResetDestinationDeleter> q;
  q.get_deleter().destination = &q;
  if (!(q = std::move(p))) {
    int* dead = nullptr;
    return *dead;
  }
  return 0;
}

int deleter_assignment_replenishes_destination_ok() {
  std::unique_ptr<Listener, ResetDestinationDeleter> p;
  std::unique_ptr<Listener, ResetDestinationDeleter> q;
  q.get_deleter().destination = &q;
  q.get_deleter().replenish = true;
  return (q = std::move(p))->value;
}

// releasing the old pointee runs after the new pointer is stored, and may reset the target
struct ResetTargetDeleter {
  std::shared_ptr<Listener>* target;
  void operator()(Listener* listener) const {
    delete listener;
    target->reset();
  }
};

int shared_old_deleter_resets_target_bad() {
  std::shared_ptr<Listener> q;
  q = std::shared_ptr<Listener>(new Listener(), ResetTargetDeleter{&q});
  if (!(q = std::make_shared<Listener>())) {
    int* dead = nullptr;
    return *dead;
  }
  return 0;
}

struct ResetOwnerOnDestruction {
  std::unique_ptr<ResetOwnerOnDestruction>* owner;
  ~ResetOwnerOnDestruction() {
    if (owner) {
      owner->reset();
    }
  }
};

int unique_old_pointee_destructor_resets_target_bad() {
  std::unique_ptr<ResetOwnerOnDestruction> q;
  q.reset(new ResetOwnerOnDestruction{&q});
  std::unique_ptr<ResetOwnerOnDestruction> p(new ResetOwnerOnDestruction{nullptr});
  if (!(q = std::move(p))) {
    int* dead = nullptr;
    return *dead;
  }
  return 0;
}

// converting the source's deleter runs after the new pointer is stored and may reset the target
struct ResetTargetOnConversion {
  std::unique_ptr<Base>* target;
  void operator()(Derived* derived) const { delete derived; }
  operator std::default_delete<Base>() const {
    if (target) {
      target->reset();
    }
    return {};
  }
};

int unique_converted_deleter_resets_target_bad() {
  std::unique_ptr<Base> q;
  std::unique_ptr<Derived, ResetTargetOnConversion> p(
      new Derived(), ResetTargetOnConversion{&q});
  if (!(q = std::move(p))) {
    int* dead = nullptr;
    return *dead;
  }
  return 0;
}

// the source deleter's [pointer] type converts to the target's [Base*], here to null
struct Handle {
  Derived* raw = nullptr;
  bool expired = false;
  Handle() = default;
  Handle(std::nullptr_t) {}
  explicit Handle(Derived* derived) : raw(derived) {}
  operator Base*() const { return expired ? nullptr : raw; }
  explicit operator bool() const { return raw != nullptr; }
  friend bool operator==(Handle a, Handle b) { return a.raw == b.raw; }
  friend bool operator!=(Handle a, Handle b) { return a.raw != b.raw; }
  friend bool operator==(Handle a, std::nullptr_t) { return a.raw == nullptr; }
  friend bool operator!=(Handle a, std::nullptr_t) { return a.raw != nullptr; }
  friend bool operator==(std::nullptr_t, Handle b) { return b.raw == nullptr; }
  friend bool operator!=(std::nullptr_t, Handle b) { return b.raw != nullptr; }
};

struct HandleDeleter {
  using pointer = Handle;
  void operator()(Handle handle) const { delete handle.raw; }
  operator std::default_delete<Base>() const { return {}; }
};

int unique_handle_converts_to_null_bad() {
  std::unique_ptr<Base> q;
  Handle handle(new Derived());
  handle.expired = true;
  std::unique_ptr<Derived, HandleDeleter> p(handle);
  if (!(q = std::move(p))) {
    int* dead = nullptr;
    return *dead;
  }
  return 0;
}

// the target's class deleter is assigned from the source's std::default_delete after the store
struct ResetOnDeleterAssignment {
  std::unique_ptr<Listener, ResetOnDeleterAssignment>* destination = nullptr;
  void operator()(Listener* listener) const noexcept { delete listener; }
  ResetOnDeleterAssignment& operator=(std::default_delete<Listener>) noexcept {
    if (destination) {
      destination->reset();
    }
    return *this;
  }
};

int deleter_assigned_from_default_delete_resets_destination_bad() {
  std::unique_ptr<Listener> p(new Listener());
  std::unique_ptr<Listener, ResetOnDeleterAssignment> q;
  q.get_deleter().destination = &q;
  if (!(q = std::move(p))) {
    int* dead = nullptr;
    return *dead;
  }
  return 0;
}

} // namespace smart_ptr_assign_result
