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

} // namespace destroying_deallocation
