/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
#include <new>

// A destroying operator delete runs instead of the destructor: whether the
// object is destroyed is up to its body.
namespace destroying_deallocation {

struct ReleasesOnly {
  int* p;
  ~ReleasesOnly() { *p = 1; }
  static void operator delete(ReleasesOnly* self,
                              std::destroying_delete_t) noexcept {
    ::operator delete(self);
  }
};

void destroying_delete_skips_destructor_ok() {
  auto* owner = new ReleasesOnly{nullptr};
  delete owner;
}

void unique_ptr_destroying_delete_skips_destructor_ok() {
  std::unique_ptr<ReleasesOnly> owner(new ReleasesOnly{nullptr});
}

struct DestroysExplicitly {
  int* p;
  ~DestroysExplicitly() { *p = 1; }
  static void operator delete(DestroysExplicitly* self,
                              std::destroying_delete_t) noexcept {
    self->~DestroysExplicitly();
    ::operator delete(self);
  }
};

void destroying_delete_runs_destructor_bad() {
  auto* owner = new DestroysExplicitly{nullptr};
  delete owner;
}

void unique_ptr_destroying_delete_runs_destructor_bad() {
  std::unique_ptr<DestroysExplicitly> owner(new DestroysExplicitly{nullptr});
}

struct SetsGuard {
  int* guard;
  static void operator delete(SetsGuard* self,
                              std::destroying_delete_t) noexcept {
    *self->guard = 1;
    self->~SetsGuard();
    ::operator delete(self);
  }
};

void destroying_delete_sets_guard_bad() {
  int guard = 0;
  delete new SetsGuard{&guard};
  if (guard) {
    int* q = nullptr;
    *q = 1;
  }
}

// with a virtual destructor the destroying operator delete found from the
// dynamic type runs
struct Side {
  virtual ~Side() {}
  int padding;
};

struct DestroyedBase {
  int* guard;
  static void operator delete(DestroyedBase* self,
                              std::destroying_delete_t) noexcept;
  virtual ~DestroyedBase() {}
};

struct WithBase : Side, DestroyedBase {
  explicit WithBase(int* g) { guard = g; }
};

void DestroyedBase::operator delete(DestroyedBase* self,
                                    std::destroying_delete_t) noexcept {
  *self->guard = 1;
  self->~DestroyedBase();
  ::operator delete(self);
}

void destroying_delete_on_base_subobject_bad() {
  int guard = 0;
  DestroyedBase* owner = new WithBase(&guard);
  delete owner;
  if (guard) {
    int* q = nullptr;
    *q = 1;
  }
}

// handing a pointer the object holds to code without a body may leave what it
// points to as it was
void may_leave_target(int** target) noexcept;

struct ForwardsTarget {
  int** target;
  ~ForwardsTarget() {}
  static void operator delete(ForwardsTarget* self,
                              std::destroying_delete_t) noexcept {
    may_leave_target(self->target);
    self->~ForwardsTarget();
    ::operator delete(self);
  }
};

int forwarded_target_may_stay_null_bad() {
  int* target = nullptr;
  delete new ForwardsTarget{&target};
  return *target;
}

int forwarded_target_non_null_ok() {
  int value = 42;
  int* target = &value;
  delete new ForwardsTarget{&target};
  return *target;
}

// the same with a global the object does not reach
void may_leave_global(int** target) noexcept;
int* global_target;

struct ForwardsGlobal {
  ~ForwardsGlobal() {}
  static void operator delete(ForwardsGlobal* self,
                              std::destroying_delete_t) noexcept {
    may_leave_global(&global_target);
    self->~ForwardsGlobal();
    ::operator delete(self);
  }
};

int forwarded_global_may_stay_null_bad() {
  global_target = nullptr;
  delete new ForwardsGlobal;
  return *global_target;
}

int forwarded_global_non_null_ok() {
  int value = 42;
  global_target = &value;
  delete new ForwardsGlobal;
  return *global_target;
}

// a shared_ptr deletes through a pointer of the type its constructor, or
// reset, received; make_shared calls no deallocation function
struct SharedBase {
  static int* target;
  static void operator delete(SharedBase* self,
                              std::destroying_delete_t) noexcept;
};
int* SharedBase::target = nullptr;

struct SharedDerived final : SharedBase {
  ~SharedDerived() {}
  static void operator delete(SharedDerived* self,
                              std::destroying_delete_t) noexcept {
    target = nullptr;
    self->~SharedDerived();
    ::operator delete(self);
  }
};

void SharedBase::operator delete(SharedBase* self,
                                 std::destroying_delete_t) noexcept {
  auto* derived = static_cast<SharedDerived*>(self);
  derived->~SharedDerived();
  ::operator delete(derived);
}

int shared_ptr_deletes_as_received_base_ok() {
  int value = 42;
  SharedBase::target = &value;
  SharedBase* p = new SharedDerived;
  { std::shared_ptr<SharedBase> owner(p); }
  return *SharedBase::target;
}

int shared_ptr_deletes_as_received_derived_bad() {
  int value = 42;
  SharedBase::target = &value;
  { std::shared_ptr<SharedBase> owner(new SharedDerived); }
  return *SharedBase::target;
}

int shared_ptr_reset_deletes_as_received_bad() {
  int value = 42;
  SharedBase::target = &value;
  {
    std::shared_ptr<SharedBase> owner;
    owner.reset(new SharedDerived);
  }
  return *SharedBase::target;
}

// A destroying operator delete that destroys the object and begins one of
// the same class in its storage: the new object transparently replaces the
// old one, so the old members are the new object's.
struct Renewing {
  static Renewing* fresh;
  static int* fresh_value;
  int value;
  ~Renewing() {}
  static void operator delete(Renewing* self,
                              std::destroying_delete_t) noexcept {
    int kept = self->value;
    self->~Renewing();
    Renewing* renewed = ::new (static_cast<void*>(self)) Renewing;
    renewed->value = kept;
    fresh = renewed;
    fresh_value = &renewed->value;
  }
};
Renewing* Renewing::fresh = nullptr;
int* Renewing::fresh_value = nullptr;

int destroying_new_member_pointer_ok() {
  auto* p = new Renewing{17};
  delete p;
  int result = *Renewing::fresh_value;
  ::operator delete(Renewing::fresh);
  return result;
}

// the new object points to its own member
struct Ring {
  static Ring* fresh;
  int head;
  int* cursor;
  ~Ring() {}
  static void operator delete(Ring* self, std::destroying_delete_t) noexcept {
    int kept = self->head;
    self->~Ring();
    Ring* renewed = ::new (static_cast<void*>(self)) Ring;
    renewed->head = kept;
    renewed->cursor = &renewed->head;
    fresh = renewed;
  }
};
Ring* Ring::fresh = nullptr;

int destroying_self_pointer_ok() {
  auto* p = new Ring{17, nullptr};
  delete p;
  int result = *Ring::fresh->cursor;
  ::operator delete(Ring::fresh);
  return result;
}

// releasing the new object releases the members it took over
int destroying_old_member_after_release_bad() {
  auto* p = new Renewing{17};
  int* old = &p->value;
  delete p;
  ::operator delete(Renewing::fresh);
  return *old;
}

int make_shared_skips_class_deallocation_ok() {
  int value = 42;
  SharedBase::target = &value;
  { auto owner = std::make_shared<SharedDerived>(); }
  return *SharedBase::target;
}

} // namespace destroying_deallocation
