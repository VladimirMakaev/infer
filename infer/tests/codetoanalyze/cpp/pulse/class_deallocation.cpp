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

// without a body the deallocation function may do anything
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

// the array form
struct Element {
  int* guard;
  ~Element() {}
  static void operator delete[](void* p) noexcept {
    auto* self = static_cast<Element*>(p);
    if (self->guard != nullptr) {
      *self->guard = 1;
    }
    ::operator delete[](p);
  }
};

void array_deallocation_sets_guard_bad() {
  int guard = 0;
  auto* p = new Element[1]{{&guard}};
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

} // namespace class_deallocation
