/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
// Giving back the storage of an object destroyed in place. `p->~T()` ends the
// object's lifetime and leaves the storage, and handing that storage to `free`
// is how placement-new storage is released: it needs the storage, not a live
// object in it. That holds only for storage `free` can take: storage from
// `new`, on the stack or inside a block still reports. A delete-expression runs
// the destructor again, so it still reports, and so do uses and releases of the
// storage after it was freed.
#include <cstdlib>
#include <new>

namespace free_destroyed_storage {

struct Widget {
  int x;
  Widget() : x(0) {}
  ~Widget() {} // non-trivial, frees nothing
};

// the destructor is non-trivial only through the member
struct Holder {
  Widget w;
  int y;
};

struct Pod {
  int a;
  int b;
};

// storage for one object, inside another
struct Slot {
  int tag;
  alignas(Widget) unsigned char buf[sizeof(Widget)];
};

// ---------------------------------------------- the storage is still there: no
// report

void free_raw_after_destroy_ok() {
  void* mem = malloc(sizeof(Widget));
  if (mem == nullptr) {
    return;
  }
  Widget* w = new (mem) Widget();
  w->~Widget();
  free(mem);
}

void free_typed_after_destroy_ok() {
  void* mem = malloc(sizeof(Widget));
  if (mem == nullptr) {
    return;
  }
  Widget* w = new (mem) Widget();
  w->~Widget();
  free(w);
}

void free_member_destructor_after_destroy_ok() {
  void* mem = malloc(sizeof(Holder));
  if (mem == nullptr) {
    return;
  }
  Holder* h = new (mem) Holder();
  h->~Holder();
  free(mem);
}

void free_trivial_after_destroy_ok() {
  Pod* p = static_cast<Pod*>(malloc(sizeof(Pod)));
  if (p == nullptr) {
    return;
  }
  p->~Pod();
  free(p);
}

void realloc_after_destroy_ok() {
  void* mem = malloc(sizeof(Widget));
  if (mem == nullptr) {
    return;
  }
  Widget* w = new (mem) Widget();
  w->~Widget();
  void* bigger = realloc(mem, 2 * sizeof(Widget));
  if (bigger != nullptr) {
    free(bigger);
  } else {
    free(mem);
  }
}

// ---------------------------------------------- across a call boundary

template <class T>
void destroy_and_free(T* p) {
  if (p == nullptr) {
    return;
  }
  p->~T();
  free(p);
}

void destroy_and_free_helper_ok() {
  void* mem = malloc(sizeof(Widget));
  if (mem == nullptr) {
    return;
  }
  destroy_and_free(new (mem) Widget());
}

void release_storage(void* p) { free(p); }

void destroy_then_release_helper_ok() {
  void* mem = malloc(sizeof(Widget));
  if (mem == nullptr) {
    return;
  }
  Widget* w = new (mem) Widget();
  w->~Widget();
  release_storage(mem);
}

void destroy_only(Widget* w) { w->~Widget(); }

void destroy_helper_then_free_ok() {
  void* mem = malloc(sizeof(Widget));
  if (mem == nullptr) {
    return;
  }
  Widget* w = new (mem) Widget();
  destroy_only(w);
  free(mem);
}

template <class T>
void* destroy_and_reallocate(T* p) {
  if (p == nullptr) {
    return nullptr;
  }
  p->~T();
  return realloc(p, 2 * sizeof(T));
}

void destroy_and_reallocate_helper_ok() {
  void* mem = malloc(sizeof(Widget));
  if (mem == nullptr) {
    return;
  }
  void* bigger = destroy_and_reallocate(new (mem) Widget());
  if (bigger != nullptr) {
    free(bigger);
  } else {
    free(mem);
  }
}

template <class T>
void forward_to_destroy_and_free(T* p) {
  destroy_and_free(p);
}

void destroy_and_free_through_two_helpers_ok() {
  void* mem = malloc(sizeof(Widget));
  if (mem == nullptr) {
    return;
  }
  forward_to_destroy_and_free(new (mem) Widget());
}

// storage whose allocator is not seen is assumed to be free's to take, as the
// program that frees it assumes
void* storage_from_unseen_allocator(unsigned long size);

void free_unseen_storage_after_destroy_ok() {
  void* mem = storage_from_unseen_allocator(sizeof(Widget));
  if (mem == nullptr) {
    return;
  }
  Widget* w = new (mem) Widget();
  w->~Widget();
  free(mem);
}

// a helper that builds a new object in the storage before releasing it
// releases a live object: the caller's destroyed one only made room for it
void rebuild_and_release(void* storage) {
  if (storage == nullptr) {
    return;
  }
  Pod* p = new (storage) Pod();
  free(p);
}

void rebuild_unseen_storage_then_release_ok() {
  void* mem = storage_from_unseen_allocator(sizeof(Pod));
  if (mem == nullptr) {
    return;
  }
  Pod* p = new (mem) Pod();
  p->~Pod();
  rebuild_and_release(mem);
}

void rebuild_malloc_storage_then_release_ok() {
  void* mem = malloc(sizeof(Pod));
  if (mem == nullptr) {
    return;
  }
  Pod* p = new (mem) Pod();
  p->~Pod();
  rebuild_and_release(mem);
}

// ---------------------------------------------- the object, not the storage:
// still report

int read_member_after_destroy_then_free_bad() {
  void* mem = malloc(sizeof(Widget));
  if (mem == nullptr) {
    return 0;
  }
  Widget* w = new (mem) Widget();
  w->~Widget();
  int v = w->x;
  free(mem);
  return v;
}

// a delete-expression runs the destructor a second time
void delete_after_destroy_bad() {
  Widget* w = new Widget();
  w->~Widget();
  delete w;
}

// the callee reads the object before it frees it, and the read is what the
// caller has to satisfy
int read_and_release(Widget* w) {
  if (w == nullptr) {
    return 0;
  }
  int v = w->x;
  free(w);
  return v;
}

int read_and_release_after_destroy_bad() {
  void* mem = malloc(sizeof(Widget));
  if (mem == nullptr) {
    return 0;
  }
  Widget* w = new (mem) Widget();
  w->~Widget();
  return read_and_release(w);
}

// the helper's own release asks only for the storage, but it destroys the
// occupant first, and that needs a live one
void destroy_twice_through_helper_bad() {
  void* mem = malloc(sizeof(Widget));
  if (mem == nullptr) {
    return;
  }
  Widget* w = new (mem) Widget();
  w->~Widget();
  destroy_and_free(w);
}

// ---------------------------------------------- storage `free` cannot take:
// still report

void free_new_storage_after_destroy_bad() {
  Widget* w = new Widget();
  w->~Widget();
  free(w);
}

void realloc_new_storage_after_destroy_bad() {
  Widget* w = new Widget();
  w->~Widget();
  void* bigger = realloc(w, 2 * sizeof(Widget));
  if (bigger != nullptr) {
    free(bigger);
  }
}

// the helper's summary says it frees what it is given, and only the caller
// knows where that storage came from
void release_new_storage_through_helper_bad() {
  Widget* w = new Widget();
  w->~Widget();
  release_storage(w);
}

void free_stack_buffer_after_destroy_bad() {
  alignas(Widget) unsigned char storage[sizeof(Widget)];
  Widget* w = new (storage) Widget();
  w->~Widget();
  free(w);
}

// the local holding the buffer is no longer live at the free
void free_member_buffer_of_local_after_destroy_bad() {
  Slot slot;
  Widget* w = new (slot.buf) Widget();
  w->~Widget();
  free(w);
}

// the helper destroys the object and releases its storage, which only the
// caller's storage can make valid
void destroy_and_free_stack_buffer_bad() {
  alignas(Widget) unsigned char storage[sizeof(Widget)];
  destroy_and_free(new (storage) Widget());
}

void destroy_and_free_new_storage_bad() { destroy_and_free(new Widget()); }

void destroy_and_free_inside_block_bad() {
  void* block = malloc(2 * sizeof(Widget));
  if (block == nullptr) {
    return;
  }
  destroy_and_free(new (static_cast<unsigned char*>(block) + sizeof(Widget))
                       Widget());
  free(block);
}

void destroy_and_reallocate_stack_buffer_bad() {
  alignas(Widget) unsigned char storage[sizeof(Widget)];
  void* bigger = destroy_and_reallocate(new (storage) Widget());
  if (bigger != nullptr) {
    free(bigger);
  }
}

void destroy_and_free_through_two_helpers_stack_buffer_bad() {
  alignas(Widget) unsigned char storage[sizeof(Widget)];
  forward_to_destroy_and_free(new (storage) Widget());
}

void free_inside_block_after_destroy_bad() {
  void* block = malloc(2 * sizeof(Widget));
  if (block == nullptr) {
    return;
  }
  Widget* w = new (static_cast<unsigned char*>(block) + sizeof(Widget)) Widget();
  w->~Widget();
  free(w);
  free(block);
}

// a stack object's storage is not free's to give back either
void free_destroyed_stack_object_bad() {
  Widget w;
  w.~Widget();
  free(&w);
}

// ---------------------------------------------- the storage is gone once it is
// freed: still report, at the access that is wrong

void double_free_after_destroy_bad() {
  void* mem = malloc(sizeof(Widget));
  if (mem == nullptr) {
    return;
  }
  Widget* w = new (mem) Widget();
  w->~Widget();
  free(mem);
  free(mem);
}

int use_after_free_after_destroy_bad() {
  void* mem = malloc(sizeof(Widget));
  if (mem == nullptr) {
    return 0;
  }
  Widget* w = new (mem) Widget();
  w->~Widget();
  free(mem);
  return w->x;
}

void double_release_helper_after_destroy_bad() {
  void* mem = malloc(sizeof(Widget));
  if (mem == nullptr) {
    return;
  }
  Widget* w = new (mem) Widget();
  w->~Widget();
  release_storage(mem);
  release_storage(mem);
}

// placement new reuses destroyed storage, never freed storage
int rebuild_in_freed_storage_bad() {
  void* mem = malloc(sizeof(Widget));
  if (mem == nullptr) {
    return 0;
  }
  Widget* w = new (mem) Widget();
  w->~Widget();
  free(mem);
  Widget* again = new (mem) Widget();
  return again->x;
}

// the same with storage none of whose contents was accessed before the free
int rebuild_in_freed_parameter_storage_bad(Pod* p) {
  if (p == nullptr) {
    return 0;
  }
  p->~Pod();
  free(p);
  Pod* again = new (p) Pod();
  return again->a;
}

// destroying the occupant does not give the storage back
void destroy_without_free_bad() {
  void* mem = malloc(sizeof(Widget));
  if (mem == nullptr) {
    return;
  }
  Widget* w = new (mem) Widget();
  w->~Widget();
}

} // namespace free_destroyed_storage
