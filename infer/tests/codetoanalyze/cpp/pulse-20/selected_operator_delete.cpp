/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <new>

namespace selected_operator_delete {

struct Arena {
  alignas(64) char buf[128];
};

// A destroying operator delete runs instead of the destructor.
struct Recycled {
  int value;
  ~Recycled() {}
  void operator delete(Recycled* p, std::destroying_delete_t) { p->value = 0; }
};

int destroying_delete_recycles_ok(Arena& arena) {
  Recycled* object = new (arena.buf) Recycled();
  delete object;
  return object->value;
}

struct Freed {
  int value;
  void operator delete(Freed* p, std::destroying_delete_t) {
    p->~Freed();
    ::operator delete(p);
  }
};

int destroying_delete_frees_bad() {
  Freed* object = new Freed();
  delete object;
  return object->value;
}

// An over-aligned type selects the aligned deallocation function.
struct alignas(32) Aligned {
  int value;
  static void operator delete(void*, std::align_val_t) {}
};

int aligned_storage_reuse_ok(Arena& arena) {
  Aligned* object = new (arena.buf) Aligned();
  delete object;
  return arena.buf[0];
}

struct alignas(32) AlignedForwarding {
  int value;
  static void operator delete(void* p, std::align_val_t al) {
    ::operator delete(p, al);
  }
};

int aligned_forwarding_use_after_delete_bad() {
  AlignedForwarding* object = new AlignedForwarding();
  delete object;
  return object->value;
}

} // namespace selected_operator_delete
