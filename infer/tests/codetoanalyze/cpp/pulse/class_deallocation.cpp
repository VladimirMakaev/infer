/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <memory>
#include <new>
#include <vector>
#if __cplusplus >= 201703L
#include <optional>
#endif

// a placement form of the global operator delete is an ordinary function
void operator delete(void* p, int) noexcept { *static_cast<int*>(p) = 1; }
void operator delete(void*, char) noexcept {}
// defined in no translation unit of this test
void operator delete(void*, long) noexcept;

// a function merely named like the C++ operator
void operator_delete(void*) noexcept {}

// A delete expression runs the destructor, then the deallocation function
// selected for the class: its own operator delete, one inherited from a base,
// or the global one.
namespace class_deallocation {

// forwards to the global operator delete: deleting it releases the storage
// and does nothing else
struct Forwarding {
  int number;
  int* guard;
  void* buffer;
  Forwarding(int* g, void* b) : number(7), guard(g), buffer(b) {}
  ~Forwarding() {}
  static void operator delete(void* p) noexcept { ::operator delete(p); }
};

void forwarding_delete_leaks_buffer_bad() {
  auto* p = new Forwarding(nullptr, std::malloc(8));
  delete p;
}

void forwarding_delete_leaves_guard_ok() {
  int guard = 0;
  delete new Forwarding(&guard, nullptr);
  if (guard) {
    int* q = nullptr;
    *q = 1;
  }
}

int forwarding_delete_releases_fields_bad() {
  auto* p = new Forwarding(nullptr, nullptr);
  int* number = &p->number;
  delete p;
  return *number;
}

// the deallocation function uses what the object holds before it releases
// the storage
struct Releasing {
  int* guard;
  void* buffer;
  FILE* file;
  Releasing(int* g, void* b, FILE* f) : guard(g), buffer(b), file(f) {}
  ~Releasing() {}
  static void operator delete(void* p) noexcept {
    auto* self = static_cast<Releasing*>(p);
    if (self->guard != nullptr) {
      *self->guard = 1;
    }
    std::free(self->buffer);
    if (self->file != nullptr) {
      std::fclose(self->file);
    }
    ::operator delete(p);
  }
};

void deallocation_sets_guard_bad() {
  int guard = 0;
  delete new Releasing(&guard, nullptr, nullptr);
  if (guard) {
    int* q = nullptr;
    *q = 1;
  }
}

void deallocation_frees_buffer_ok() {
  delete new Releasing(nullptr, std::malloc(8), nullptr);
}

void deallocation_closes_file_ok() {
  FILE* f = std::fopen("data", "r");
  if (f == nullptr) {
    return;
  }
  delete new Releasing(nullptr, nullptr, f);
}

// the deallocation function reads the storage as the first member of the
// object, which is at the same address
struct Held {
  int* guard;
  void* buffer;
};

struct HeldOwner {
  Held held;
  ~HeldOwner() {}
  static void operator delete(void* p) noexcept {
    Held held;
    std::memcpy(&held, p, sizeof held);
    if (held.guard != nullptr) {
      *held.guard = 1;
    }
    std::free(held.buffer);
    ::operator delete(p);
  }
};

void first_member_deallocation_sets_guard_bad() {
  int guard = 0;
  delete new HeldOwner{{&guard, nullptr}};
  if (guard) {
    int* q = nullptr;
    *q = 1;
  }
}

void first_member_deallocation_frees_buffer_ok() {
  delete new HeldOwner{{nullptr, std::malloc(8)}};
}

// the same, with the deallocation function in an empty base: the class keeps
// a standard layout, so its first member is still at its address
struct ReleasesHeld {
  static void operator delete(void* p) noexcept {
    Held held;
    std::memcpy(&held, p, sizeof held);
    if (held.guard != nullptr) {
      *held.guard = 1;
    }
    std::free(held.buffer);
    ::operator delete(p);
  }
};

struct HeldBelowBase : ReleasesHeld {
  Held held;
  ~HeldBelowBase() {}
};

void base_first_member_deallocation_sets_guard_bad() {
  int guard = 0;
  auto* owner = new HeldBelowBase;
  owner->held = {&guard, nullptr};
  delete owner;
  if (guard) {
    int* q = nullptr;
    *q = 1;
  }
}

void base_first_member_deallocation_frees_buffer_ok() {
  auto* owner = new HeldBelowBase;
  owner->held = {nullptr, std::malloc(8)};
  delete owner;
}

// the deallocation function is inherited from a base
struct Derived : Releasing {
  Derived(int* g, void* b) : Releasing(g, b, nullptr) {}
};

void inherited_deallocation_frees_buffer_ok() {
  delete new Derived(nullptr, std::malloc(8));
}

void inherited_deallocation_sets_guard_bad() {
  int guard = 0;
  delete new Derived(&guard, nullptr);
  if (guard) {
    int* q = nullptr;
    *q = 1;
  }
}

// a qualified delete calls the global operator delete
void global_delete_leaks_buffer_bad() {
  ::delete new Releasing(nullptr, std::malloc(8), nullptr);
}

// Without a body (defined in no translation unit of this test), the
// deallocation function may do anything with what the object reaches, or no
// more than the global one: both outcomes are kept.
struct Opaque {
  int* guard;
  explicit Opaque(int* g) : guard(g) {}
  ~Opaque() {}
  static void operator delete(void* p) noexcept;
};

void opaque_deallocation_may_set_guard_bad() {
  int guard = 0;
  delete new Opaque(&guard);
  if (guard) {
    int* q = nullptr;
    *q = 1;
  }
}

struct OpaqueSlot {
  int** slot;
  ~OpaqueSlot() {}
  static void operator delete(void* p) noexcept;
};

int opaque_deallocation_keeps_earlier_delete_bad() {
  int* value = new int(21);
  delete value;
  auto* holder = new OpaqueSlot{&value};
  delete holder;
  return *value;
}

void opaque_deallocation_keeps_malloc_ownership_bad() {
  int* value = static_cast<int*>(std::malloc(sizeof(int)));
  auto* holder = new OpaqueSlot{&value};
  delete holder;
}

int opaque_deallocation_then_release_ok() {
  int* value = new int(42);
  auto* holder = new OpaqueSlot{&value};
  delete holder;
  int result = *value;
  delete value;
  return result;
}

// the same through a virtual destructor, with a member whose destructor is
// trivial
struct GuardMember {
  int* guard;
  ~GuardMember() = default;
};

struct OpaqueBase {
  GuardMember member;
  explicit OpaqueBase(int* guard) : member{guard} {}
  virtual ~OpaqueBase() {}
};

struct OpaqueDerived : OpaqueBase {
  using OpaqueBase::OpaqueBase;
  static void operator delete(void* p) noexcept;
};

void virtual_opaque_deallocation_may_set_guard_bad() {
  int guard = 0;
  OpaqueBase* p = new OpaqueDerived(&guard);
  delete p;
  if (guard) {
    int* q = nullptr;
    *q = 1;
  }
}

// the sized form
struct Sized {
  void* buffer;
  explicit Sized(void* b) : buffer(b) {}
  ~Sized() {}
  static void operator delete(void* p, std::size_t) noexcept {
    ::operator delete(p);
  }
};

void sized_delete_leaks_buffer_bad() { delete new Sized(std::malloc(8)); }

// the array form; it receives the start of the allocation, not an element
struct Element {
  static int* guard;
  ~Element() {}
  static void operator delete[](void* p) noexcept {
    *guard = 1;
    ::operator delete[](p);
  }
};
int* Element::guard = nullptr;

void array_deallocation_sets_guard_bad() {
  int guard = 0;
  Element::guard = &guard;
  auto* p = new Element[1];
  delete[] p;
  if (guard) {
    int* q = nullptr;
    *q = 1;
  }
}

struct ScalarOnly {
  int* guard;
  ~ScalarOnly() {}
  static void operator delete(void* p) noexcept {
    *static_cast<ScalarOnly*>(p)->guard = 1;
    ::operator delete(p);
  }
};

void array_delete_skips_scalar_deallocation_ok() {
  int guard = 0;
  auto* p = new ScalarOnly[1]{{&guard}};
  delete[] p;
  if (guard) {
    int* q = nullptr;
    *q = 1;
  }
}

// a virtual destructor: the deallocation function of the dynamic type runs
struct Base {
  int* guard;
  explicit Base(int* g) : guard(g) {}
  virtual ~Base() {}
};

struct ReleasingDerived : Base {
  explicit ReleasingDerived(int* g) : Base(g) {}
  static void operator delete(void* p) noexcept {
    *static_cast<ReleasingDerived*>(p)->guard = 1;
    ::operator delete(p);
  }
};

void virtual_delete_runs_derived_deallocation_bad() {
  int guard = 0;
  Base* p = new ReleasingDerived(&guard);
  delete p;
  if (guard) {
    int* q = nullptr;
    *q = 1;
  }
}

void qualified_delete_skips_derived_deallocation_ok() {
  int guard = 0;
  Base* p = new ReleasingDerived(&guard);
  ::delete p;
  if (guard) {
    int* q = nullptr;
    *q = 1;
  }
}

// the deallocation function begins the lifetime of a new object in the
// storage, as a pool handing it out again does: the storage is not released
struct Pooled {
  int value;
  static Pooled* cached;
  static void operator delete(void* p) noexcept {
    cached = ::new (p) Pooled{42};
  }
};
Pooled* Pooled::cached = nullptr;

int pooled_storage_holds_new_object_ok() {
  Pooled fallback{7};
  Pooled::cached = &fallback;
  auto* p = new Pooled{1};
  delete p;
  int value = Pooled::cached->value;
  ::delete Pooled::cached;
  return value;
}

int pooled_new_object_released_then_read_bad() {
  auto* p = new Pooled{1};
  delete p;
  ::delete Pooled::cached;
  return p->value;
}

int pooled_storage_released_by_global_delete_bad() {
  auto* p = new Pooled{2};
  ::delete p;
  return p->value;
}

// smart pointers delete like a delete expression
void unique_ptr_forwarding_delete_leaks_buffer_bad() {
  std::unique_ptr<Forwarding> p(new Forwarding(nullptr, std::malloc(8)));
}

void unique_ptr_deallocation_frees_buffer_ok() {
  std::unique_ptr<Releasing> p(new Releasing(nullptr, std::malloc(8), nullptr));
}

void unique_ptr_deallocation_sets_guard_bad() {
  int guard = 0;
  { std::unique_ptr<Releasing> p(new Releasing(&guard, nullptr, nullptr)); }
  if (guard) {
    int* q = nullptr;
    *q = 1;
  }
}

void unique_ptr_array_skips_scalar_deallocation_ok() {
  int guard = 0;
  { std::unique_ptr<ScalarOnly[]> p(new ScalarOnly[1]{{&guard}}); }
  if (guard) {
    int* q = nullptr;
    *q = 1;
  }
}

// containers destroy their elements without deleting them
void vector_pop_back_skips_deallocation_ok() {
  int guard = 0;
  std::vector<Releasing> v;
  v.reserve(1);
  v.emplace_back(&guard, nullptr, nullptr);
  v.pop_back();
  if (guard) {
    int* q = nullptr;
    *q = 1;
  }
}

void vector_pop_back_leaks_buffer_bad() {
  std::vector<Releasing> v;
  v.reserve(1);
  v.emplace_back(nullptr, std::malloc(8), nullptr);
  v.pop_back();
}

#if __cplusplus >= 201703L
void optional_reset_skips_deallocation_ok() {
  int guard = 0;
  std::optional<Releasing> o;
  o.emplace(&guard, nullptr, nullptr);
  o.reset();
  if (guard) {
    int* q = nullptr;
    *q = 1;
  }
}
#endif

// the global operator delete function itself releases the storage
int operator_delete_releases_storage_bad() {
  int* p = static_cast<int*>(::operator new(sizeof(int)));
  *p = 1;
  ::operator delete(p);
  return *p;
}

void destroy_then_release_leaks_buffer_bad() {
  auto* p = new Forwarding(nullptr, std::malloc(8));
  p->~Forwarding();
  ::operator delete(p);
}

void destroy_then_release_ok() {
  auto* p = new Forwarding(nullptr, nullptr);
  p->~Forwarding();
  ::operator delete(p);
}

int global_placement_delete_runs_its_body_ok() {
  auto* p = new int(0);
  ::operator delete(p, 99);
  int result = *p;
  ::operator delete(p);
  return result;
}

void global_placement_delete_runs_its_body_bad() {
  auto* p = new int(0);
  ::operator delete(p, 99);
  if (*p == 1) {
    int* q = nullptr;
    *q = 1;
  }
  ::operator delete(p);
}

// a placement form runs its body only: it does not release the storage, and an
// earlier release of the storage stays
void empty_placement_delete_keeps_malloc_ownership_bad() {
  void* p = std::malloc(sizeof(int));
  if (p == nullptr) {
    return;
  }
  ::operator delete(p, 'x');
}

void empty_placement_delete_then_free_ok() {
  void* p = std::malloc(sizeof(int));
  if (p == nullptr) {
    return;
  }
  ::operator delete(p, 'x');
  std::free(p);
}

void placement_delete_after_delete_bad() {
  auto* p = new int(0);
  delete p;
  ::operator delete(p, 0);
}

void placement_delete_before_delete_ok() {
  auto* p = new int(0);
  ::operator delete(p, 0);
  delete p;
}

// a placement form without a body anywhere is an unknown call, not a release,
// unlike the global operator delete itself
int declared_placement_delete_keeps_object_ok() {
  auto* p = new int(42);
  ::operator delete(p, 0L);
  int answer = *p;
  delete p;
  return answer;
}

int standard_delete_function_releases_object_bad() {
  auto* p = new int(42);
  ::operator delete(p);
  return *p;
}

// a function merely named operator_delete is an ordinary call
void unrelated_name_keeps_malloc_ownership_bad() {
  void* p = std::malloc(sizeof(int));
  if (p == nullptr) {
    return;
  }
  operator_delete(p);
}

void unrelated_name_then_free_ok() {
  void* p = std::malloc(sizeof(int));
  if (p == nullptr) {
    return;
  }
  operator_delete(p);
  std::free(p);
}

// member lookup: a declaration reached through a shared virtual base is hidden
// by one in a class derived from that base
int* observed;
int* substitute;

struct DominatedBase {
  static void operator delete(void* p) noexcept {
    observed = substitute;
    ::operator delete(p);
  }
};

struct Preferred : virtual DominatedBase {
  static void operator delete(void* p) noexcept { ::operator delete(p); }
};

struct PreferredMiddle : Preferred {};

struct DominatedItem : virtual DominatedBase, PreferredMiddle {};

int direct_delete_uses_preferred_ok() {
  int value = 42;
  observed = &value;
  substitute = nullptr;
  delete new DominatedItem;
  return *observed;
}

int direct_delete_uses_preferred_bad() {
  int value = 42;
  observed = nullptr;
  substitute = &value;
  delete new DominatedItem;
  return *observed;
}

int unique_ptr_delete_uses_preferred_ok() {
  int value = 42;
  observed = &value;
  substitute = nullptr;
  { std::unique_ptr<DominatedItem> item(new DominatedItem); }
  return *observed;
}

int unique_ptr_delete_uses_preferred_bad() {
  int value = 42;
  observed = nullptr;
  substitute = &value;
  { std::unique_ptr<DominatedItem> item(new DominatedItem); }
  return *observed;
}

int shared_ptr_delete_uses_preferred_ok() {
  int value = 42;
  observed = &value;
  substitute = nullptr;
  { std::shared_ptr<DominatedItem> item(new DominatedItem); }
  return *observed;
}

int shared_ptr_delete_uses_preferred_bad() {
  int value = 42;
  observed = nullptr;
  substitute = &value;
  { std::shared_ptr<DominatedItem> item(new DominatedItem); }
  return *observed;
}

// a sized deallocation function receives the size of the object
struct SizeChecking {
  static int* guard;
  ~SizeChecking() {}
  static void operator delete(void* p, std::size_t bytes) noexcept {
    if (bytes != sizeof(SizeChecking)) {
      *guard = 1;
    }
    ::operator delete(p);
  }
};
int* SizeChecking::guard = nullptr;

void sized_deallocation_gets_object_size_ok() {
  int guard = 0;
  SizeChecking::guard = &guard;
  delete new SizeChecking;
  if (guard) {
    int* q = nullptr;
    *q = 1;
  }
}

struct SizeReporting {
  static int* guard;
  ~SizeReporting() {}
  static void operator delete(void* p, std::size_t bytes) noexcept {
    if (bytes == sizeof(SizeReporting)) {
      *guard = 1;
    }
    ::operator delete(p);
  }
};
int* SizeReporting::guard = nullptr;

void sized_deallocation_gets_object_size_bad() {
  int guard = 0;
  SizeReporting::guard = &guard;
  delete new SizeReporting;
  if (guard) {
    int* q = nullptr;
    *q = 1;
  }
}

// the first member of a union need not be the one in use
struct HeldPointer {
  int* p;
};
struct OtherPointer {
  int* p;
};
union HeldUnion {
  HeldPointer first;
  OtherPointer second;
  ~HeldUnion() {}
  static void operator delete(void* storage) noexcept {
    HeldPointer copy;
    std::memcpy(&copy, storage, sizeof copy);
    *copy.p = 1;
    ::operator delete(storage);
  }
};

void union_second_member_in_use_ok() {
  int value = 0;
  auto* u = new HeldUnion;
  u->first.p = nullptr;
  u->second.p = &value;
  delete u;
}

#if __cplusplus >= 201703L
// an over-aligned class selects the alignment-aware form
struct alignas(64) OverAligned {
  static int* guard;
  ~OverAligned() {}
  static void operator delete(void* p) noexcept {
    *guard = 1;
    ::operator delete(p, std::align_val_t{64});
  }
  static void operator delete(void* p, std::align_val_t alignment) noexcept {
    ::operator delete(p, alignment);
  }
};
int* OverAligned::guard = nullptr;

void over_aligned_delete_skips_unaligned_form_bad() {
  int guard = 0;
  OverAligned::guard = &guard;
  delete new OverAligned;
  if (guard == 0) {
    int* q = nullptr;
    *q = 1;
  }
}

void over_aligned_unique_ptr_skips_unaligned_form_bad() {
  int guard = 0;
  OverAligned::guard = &guard;
  { std::unique_ptr<OverAligned> p(new OverAligned); }
  if (guard == 0) {
    int* q = nullptr;
    *q = 1;
  }
}

void over_aligned_unique_ptr_skips_unaligned_form_ok() {
  int guard = 0;
  OverAligned::guard = &guard;
  { std::unique_ptr<OverAligned> p(new OverAligned); }
  if (guard != 0) {
    int* q = nullptr;
    *q = 1;
  }
}

void over_aligned_shared_ptr_skips_unaligned_form_bad() {
  int guard = 0;
  OverAligned::guard = &guard;
  { std::shared_ptr<OverAligned> p(new OverAligned); }
  if (guard == 0) {
    int* q = nullptr;
    *q = 1;
  }
}

struct alignas(64) OverAlignedDerived : Base {
  static int* flag;
  OverAlignedDerived() : Base(nullptr) {}
  static void operator delete(void* p) noexcept {
    *flag = 1;
    ::operator delete(p, std::align_val_t{64});
  }
  static void operator delete(void* p, std::align_val_t alignment) noexcept {
    ::operator delete(p, alignment);
  }
};
int* OverAlignedDerived::flag = nullptr;

void virtual_over_aligned_skips_unaligned_form_bad() {
  int flag = 0;
  OverAlignedDerived::flag = &flag;
  Base* p = new OverAlignedDerived;
  delete p;
  if (flag == 0) {
    int* q = nullptr;
    *q = 1;
  }
}

void virtual_over_aligned_skips_unaligned_form_ok() {
  int flag = 0;
  OverAlignedDerived::flag = &flag;
  Base* p = new OverAlignedDerived;
  delete p;
  if (flag != 0) {
    int* q = nullptr;
    *q = 1;
  }
}
#endif

} // namespace class_deallocation
