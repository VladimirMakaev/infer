/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdint>
#include <cstdlib>
#include <memory>
#include <new>

namespace entry_objects_vs_later_storage {

// An assignment whose own `this != &o` test lets a caller explore `this == &o`.
struct Handle {
  int* p = nullptr;
  Handle& operator=(const Handle& o) {
    if (this != &o) {
      p = o.p;
    }
    return *this;
  }
};

struct Box {
  Handle handle;
};

struct Config {
  Handle handle;
};

struct Holder {
  std::shared_ptr<int> p;
};

struct Pair {
  int a;
  int b;
};

Handle global_handle;

// Addresses compared as integers in another file, see later_storage_address_bits.cpp.
bool same_bits(std::uintptr_t a, std::uintptr_t b);

// A local variable lives in the procedure's own frame, which did not exist when the procedure
// started, so it holds no object the procedure was given: neither what a reference parameter or
// `this` refers to, nor a parameter's or a global's storage. None of these assignments makes the
// parameter read what the local's constructor wrote.

int local_member_from_reference_ok(const Handle& x) {
  Box b;
  b.handle = x;
  return *x.p;
}

int local_member_from_value_ok(const Handle x) {
  Box b;
  b.handle = x;
  return *x.p;
}

int local_member_from_reference_field_ok(const Config& c) {
  Box b;
  b.handle = c.handle;
  return *c.handle.p;
}

int local_member_from_global_ok() {
  Box b;
  b.handle = global_handle;
  return *global_handle.p;
}

struct Owner {
  Handle handle;
  int copy_member_into_local_box_ok() {
    Box b;
    b.handle = handle;
    return *handle.p;
  }
  int FP_copy_member_into_new_box_ok() {
    auto b = std::make_shared<Box>();
    b->handle = handle;
    return *handle.p;
  }
};

// The same holds for addresses compared as integers.
int local_compared_with_reference_ok(const int& item) {
  Pair local;
  const bool same = same_bits(reinterpret_cast<std::uintptr_t>(&item),
                              reinterpret_cast<std::uintptr_t>(&local.a));
  if (!same) {
    return 0;
  }
  int* crash = nullptr;
  return *crash;
}

// Errors after such an assignment that do not depend on it are reported.
int local_unrelated_null_bad(const Handle& x) {
  Box b;
  b.handle = x;
  int* n = nullptr;
  return *n;
}

// Not through the assignment's aliasing: the shared_ptr copy model takes its branch for an empty
// source as a test made here, and there the null the constructor wrote is the value `x` holds.
int FP_local_shared_ptr_member_from_reference_ok(const std::shared_ptr<int>& x) {
  Holder h;
  h.p = x;
  return *x;
}

// Limitation: storage from an allocator may be that of an object the procedure was given, when the
// procedure, a call it made, or the allocator itself released that object first (see the reuse
// cases below), and the analysis cannot rule that out. These reports stay.

int FP_make_shared_member_from_reference_ok(const Handle& x) {
  auto b = std::make_shared<Box>();
  b->handle = x;
  return *x.p;
}

int FP_make_shared_member_from_value_ok(const Handle x) {
  auto b = std::make_shared<Box>();
  b->handle = x;
  return *x.p;
}

int FP_make_shared_member_from_reference_field_ok(const Config& c) {
  auto b = std::make_shared<Box>();
  b->handle = c.handle;
  return *c.handle.p;
}

int FP_make_shared_member_from_global_ok() {
  auto b = std::make_shared<Box>();
  b->handle = global_handle;
  return *global_handle.p;
}

int FP_make_shared_shared_ptr_member_from_reference_ok(const std::shared_ptr<int>& x) {
  auto h = std::make_shared<Holder>();
  h->p = x;
  return *x;
}

int FP_malloc_member_from_reference_ok(const Handle& x) {
  void* storage = malloc(sizeof(Box));
  if (storage == nullptr) {
    return 0;
  }
  Box* b = new (storage) Box();
  b->handle = x;
  int r = *x.p;
  free(storage);
  return r;
}

void* pool_allocate(unsigned long size);

int FP_unknown_allocator_member_from_reference_ok(const Handle& x) {
  Box* b = new (pool_allocate(sizeof(Box))) Box();
  b->handle = x;
  return *x.p;
}

int FP_malloc_compared_with_reference_ok(const int& item) {
  auto previous = reinterpret_cast<std::uintptr_t>(&item);
  auto* storage = static_cast<Pair*>(malloc(sizeof(Pair)));
  if (!storage) {
    return 0;
  }
  const bool reused = same_bits(previous, reinterpret_cast<std::uintptr_t>(&storage->a));
  free(storage);
  if (!reused) {
    return 0;
  }
  int* crash = nullptr;
  return *crash;
}

// The member is read before anything is assigned to it: a real null dereference.
int read_before_assign_bad(const Handle& x) {
  Box b;
  int r = *b.handle.p;
  b.handle = x;
  return r;
}

// What a pointer formal points to may no longer exist, here because the procedure deleted it; the
// use after delete stays.
void deleted_parameter_bad(Handle* x) {
  delete x;
  Box b;
  b.handle = *x;
}

// An integer has no object identity: the address it holds may be that of the local.
int FP_member_from_integer_address_ok(unsigned long address) {
  Box b;
  b.handle = *reinterpret_cast<Handle*>(address);
  return *reinterpret_cast<Handle*>(address)->p;
}

unsigned long next_cookie();

// A comparison the program makes is never decided by where storage came from.
int compared_address_bad() {
  Box b;
  if (reinterpret_cast<unsigned long>(&b.handle) == next_cookie()) {
    int* n = nullptr;
    return *n;
  }
  return 0;
}

int parameter_unrelated_null_bad(Box* b, const Handle& x) {
  b->handle = x;
  int* n = nullptr;
  return *n;
}

int make_shared_unrelated_null_bad(const Handle& x) {
  auto b = std::make_shared<Box>();
  b->handle = x;
  int* n = nullptr;
  return *n;
}

// Once storage the procedure was given is released, malloc may hand out the same address again,
// and a pointer or reference into it may name the new object: released through another formal,
// by an unknown function, by a callee, or by a zero-size realloc that reports failure.

int malloc_reuse_distinct_root_bad(int* item, Pair* owner) {
  auto previous = reinterpret_cast<std::uintptr_t>(item);
  free(owner);
  auto* storage = static_cast<Pair*>(malloc(sizeof(Pair)));
  if (!storage) {
    return 0;
  }
  const bool reused = same_bits(previous, reinterpret_cast<std::uintptr_t>(&storage->a));
  free(storage);
  if (!reused) {
    return 0;
  }
  int* crash = nullptr;
  return *crash;
}

int call_malloc_reuse_distinct_root_bad() {
  auto* storage = static_cast<Pair*>(malloc(sizeof(Pair)));
  if (!storage) {
    return 0;
  }
  return malloc_reuse_distinct_root_bad(&storage->a, storage);
}

int malloc_reuse_alias_bad(void* entry, void* owner) {
  auto previous = reinterpret_cast<std::uintptr_t>(entry);
  free(owner);
  void* storage = malloc(16);
  if (!storage) {
    return 0;
  }
  const bool reused = same_bits(previous, reinterpret_cast<std::uintptr_t>(storage));
  free(storage);
  if (!reused) {
    return 0;
  }
  int* crash = nullptr;
  return *crash;
}

int call_malloc_reuse_alias_bad() {
  void* storage = malloc(16);
  if (!storage) {
    return 0;
  }
  return malloc_reuse_alias_bad(storage, storage);
}

int malloc_reuse_reference_bad(const int& item, Pair* owner) {
  auto previous = reinterpret_cast<std::uintptr_t>(&item);
  free(owner);
  auto* storage = static_cast<Pair*>(malloc(sizeof(Pair)));
  if (!storage) {
    return 0;
  }
  const bool reused = same_bits(previous, reinterpret_cast<std::uintptr_t>(&storage->a));
  free(storage);
  if (!reused) {
    return 0;
  }
  int* crash = nullptr;
  return *crash;
}

void release_elsewhere(Pair* pair);

int external_release_reuse_bad(Pair& entry) {
  auto previous = reinterpret_cast<std::uintptr_t>(&entry);
  release_elsewhere(&entry);
  auto* storage = static_cast<Pair*>(malloc(sizeof(Pair)));
  if (!storage) {
    return 0;
  }
  const bool reused = same_bits(previous, reinterpret_cast<std::uintptr_t>(storage));
  free(storage);
  if (!reused) {
    return 0;
  }
  int* crash = nullptr;
  return *crash;
}

Pair* renew(Pair* old) {
  free(old);
  return static_cast<Pair*>(malloc(sizeof(Pair)));
}

int renew_reuse_bad(const int& item, Pair* owner) {
  auto previous = reinterpret_cast<std::uintptr_t>(&item);
  Pair* storage = renew(owner);
  if (!storage) {
    return 0;
  }
  const bool reused = same_bits(previous, reinterpret_cast<std::uintptr_t>(&storage->a));
  free(storage);
  if (!reused) {
    return 0;
  }
  int* crash = nullptr;
  return *crash;
}

void renew_slot(Pair** slot) {
  free(*slot);
  *slot = static_cast<Pair*>(malloc(sizeof(Pair)));
}

int renew_slot_reuse_bad(const int& item, Pair** slot) {
  auto previous = reinterpret_cast<std::uintptr_t>(&item);
  renew_slot(slot);
  Pair* storage = *slot;
  if (!storage) {
    return 0;
  }
  const bool reused = same_bits(previous, reinterpret_cast<std::uintptr_t>(&storage->a));
  free(storage);
  if (!reused) {
    return 0;
  }
  int* crash = nullptr;
  return *crash;
}

// realloc(p, 0) may free p and still return null.
bool discard_if_zero_size(Pair* pair) {
  void* after = realloc(pair, 0);
  if (!after) {
    return true;
  }
  free(after);
  return false;
}

int zero_size_realloc_reuse_bad(Pair& entry) {
  auto previous = reinterpret_cast<std::uintptr_t>(&entry);
  if (!discard_if_zero_size(&entry)) {
    return 0;
  }
  auto* storage = static_cast<Pair*>(malloc(sizeof(Pair)));
  if (!storage) {
    return 0;
  }
  const bool reused = same_bits(previous, reinterpret_cast<std::uintptr_t>(storage));
  free(storage);
  if (!reused) {
    return 0;
  }
  int* crash = nullptr;
  return *crash;
}

} // namespace entry_objects_vs_later_storage
