/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <new>

// A delete expression runs the destructor, then the operator delete it
// selected: a class-specific one need not free the storage.
namespace selected_operator_delete {

struct Arena {
  alignas(16) char buf[64];
};

// The arena owns the storage: deleting an object leaves it there.
struct ArenaObject {
  int value;
  static void operator delete(void*) {}
};

int arena_storage_reuse_ok(Arena& arena) {
  ArenaObject* object = new (arena.buf) ArenaObject();
  delete object;
  return arena.buf[0];
}

int null_arena_object_delete_ok() {
  ArenaObject* object = nullptr;
  delete object;
  return 0;
}

// A class-specific operator delete that frees the storage.
struct Forwarding {
  int value;
  static void operator delete(void* p) { ::operator delete(p); }
};

int forwarding_use_after_delete_bad() {
  Forwarding* object = new Forwarding();
  delete object;
  return object->value;
}

int forwarding_double_delete_bad() {
  Forwarding* object = new Forwarding();
  delete object;
  delete object;
  return 0;
}

// Sized deallocation functions get the size of the object.
struct Sized {
  int value;
  static void operator delete(void*, std::size_t) {}
};

int sized_storage_reuse_ok(Arena& arena) {
  Sized* object = new (arena.buf) Sized();
  delete object;
  return arena.buf[0];
}

struct SizedForwarding {
  int value;
  static void operator delete(void* p, std::size_t) { ::operator delete(p); }
};

int sized_forwarding_use_after_delete_bad() {
  SizedForwarding* object = new SizedForwarding();
  delete object;
  return object->value;
}

// The array form selects operator delete[].
struct ArrayElement {
  int value;
  static void operator delete[](void*) {}
};

int array_storage_reuse_ok(Arena& arena) {
  ArrayElement* objects = new (arena.buf) ArrayElement[2];
  delete[] objects;
  return arena.buf[0];
}

// Without a class-specific operator delete, the storage is freed.
struct Plain {
  int value;
};

int plain_use_after_delete_bad() {
  Plain* object = new Plain();
  delete object;
  return object->value;
}

// A virtual destructor runs the destructor of the dynamic type, when it is
// known.
struct Base {
  virtual ~Base() {}
};

struct Derived : Base {
  int* out;
  explicit Derived(int* o) : out(o) {}
  ~Derived() override { *out = 1; }
};

void virtual_delete_known_type_bad() {
  Base* base = new Derived(nullptr);
  delete base;
}

void virtual_delete_known_type_ok() {
  int x = 0;
  Base* base = new Derived(&x);
  delete base;
}

void virtual_delete_unknown_type_ok(Base* base) { delete base; }

struct ForwardingBase {
  virtual ~ForwardingBase() {}
  static void operator delete(void* p) { ::operator delete(p); }
};

struct ForwardingDerived : ForwardingBase {
  int* out;
  explicit ForwardingDerived(int* o) : out(o) {}
  ~ForwardingDerived() override { *out = 1; }
};

void class_delete_virtual_known_type_bad() {
  ForwardingBase* base = new ForwardingDerived(nullptr);
  delete base;
}

void class_delete_virtual_known_type_ok() {
  int x = 0;
  ForwardingBase* base = new ForwardingDerived(&x);
  delete base;
}

struct ArenaBase {
  virtual ~ArenaBase() {}
  static void operator delete(void*) {}
};

struct ArenaDerived : ArenaBase {
  int value = 0;
};

int arena_virtual_storage_reuse_ok(Arena& arena) {
  ArenaBase* base = new (arena.buf) ArenaDerived();
  delete base;
  return arena.buf[0];
}

} // namespace selected_operator_delete
