/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <memory>
#include <new>

namespace class_deallocation_effect {

// A delete expression runs the destructor, then the deallocation function that clang selects. It
// is run here when the class declares a single usual one, taking only the pointer, with the
// destructor of the dynamic type when the destructor is virtual. ::delete uses the global one. A
// selection among several forms, or of a form with a size, is not run but approximated by an
// unknown effect on the object.

int* target;

struct Alias {
  int* value;
  ~Alias() = default;
};

// destroying a trivially destructible local does nothing
void cleanup_alias(int* p) {
  Alias alias{p};
  (void)alias;
}

struct ThroughHelper {
  int* value;
  ~ThroughHelper() { cleanup_alias(value); }
  static void operator delete(void* storage) noexcept {
    *target = 1;
    ::operator delete(storage);
  }
};

struct DirectMember {
  Alias alias;
  ~DirectMember() {}
  static void operator delete(void* storage) noexcept {
    *target = 1;
    ::operator delete(storage);
  }
};

void deallocation_after_helper_destructor_bad() {
  int flag = 0;
  target = &flag;
  delete new ThroughHelper{&flag};
  target = nullptr;
  if (flag == 1) {
    int* invalid = nullptr;
    *invalid = 1;
  }
}

void deallocation_after_member_destructor_bad() {
  int flag = 0;
  target = &flag;
  delete new DirectMember{Alias{&flag}};
  target = nullptr;
  if (flag == 1) {
    int* invalid = nullptr;
    *invalid = 1;
  }
}

// Through a virtual destructor, the destructor and the deallocation function of the dynamic type.
struct Base {
  virtual ~Base() {}
};

struct Derived : Base {
  ~Derived() override { *target = 1; }
  static void operator delete(void* p) noexcept {
    if (*target == 0) {
      *target = 2;
    }
    ::operator delete(p);
  }
};

void virtual_destructor_before_deallocation_ok() {
  int guard = 0;
  target = &guard;
  Base* p = new Derived;
  delete p;
  target = nullptr;
  if (guard == 2) {
    *(int*)nullptr = 1;
  }
}

void exact_destructor_before_deallocation_ok() {
  int guard = 0;
  target = &guard;
  delete new Derived;
  target = nullptr;
  if (guard == 2) {
    *(int*)nullptr = 1;
  }
}

struct Counted : Base {
  static void operator delete(void* p) noexcept {
    *target = 1;
    ::operator delete(p);
  }
};

void virtual_delete_runs_derived_deallocation_bad() {
  int guard = 0;
  target = &guard;
  Base* p = new Counted;
  delete p;
  target = nullptr;
  if (guard) {
    *(int*)nullptr = 1;
  }
}

void qualified_global_delete_bypasses_derived_deallocation_ok() {
  int guard = 0;
  target = &guard;
  Base* p = new Counted;
  ::delete p;
  target = nullptr;
  if (guard) {
    *(int*)nullptr = 1;
  }
}

// A deallocation function that only forwards to the global one writes nothing.
struct Forwards {
  int* guard;
  ~Forwards() {}
  static void operator delete(void* storage) noexcept { ::operator delete(storage); }
};

void forwarding_deallocation_keeps_guard_ok() {
  int guard = 0;
  delete new Forwards{&guard};
  if (guard != 0) {
    *(int*)nullptr = 1;
  }
}

// Only a sized form: not run, so its size is never invented.
struct OnlySized {
  ~OnlySized() {}
  static void operator delete(void* p, std::size_t n);
};

void OnlySized::operator delete(void* p, std::size_t n) {
  if (n != sizeof(OnlySized)) {
    *target = 1;
  }
  ::operator delete(p);
}

void sized_deallocation_ok() {
  int guard = 0;
  target = &guard;
  delete new OnlySized;
  target = nullptr;
  if (guard) {
    *(int*)nullptr = 1;
  }
}

// Arrays use operator delete[].
struct Item {
  ~Item() {}
  static void operator delete(void* p) noexcept { ::operator delete(p); }
  static void operator delete[](void* p) noexcept {
    *target = 1;
    ::operator delete[](p);
  }
};

void array_delete_runs_array_deallocation_bad() {
  int guard = 0;
  target = &guard;
  delete[] new Item[2];
  target = nullptr;
  if (guard) {
    *(int*)nullptr = 1;
  }
}

void unique_ptr_array_runs_array_deallocation_bad() {
  int guard = 0;
  target = &guard;
  { std::unique_ptr<Item[]> p(new Item[2]); }
  target = nullptr;
  if (guard) {
    *(int*)nullptr = 1;
  }
}

void scalar_delete_runs_scalar_deallocation_ok() {
  int guard = 0;
  target = &guard;
  delete new Item;
  target = nullptr;
  if (guard) {
    *(int*)nullptr = 1;
  }
}

// Default deleters delete what new allocated; make_shared and allocate_shared keep the object in
// storage of the control block, which no deallocation function of the class releases.
struct ClassDelete {
  ~ClassDelete() {}
  static void operator delete(void* p) noexcept {
    *target = 1;
    ::operator delete(p);
  }
};

void unique_ptr_from_new_runs_deallocation_bad() {
  int guard = 0;
  target = &guard;
  { std::unique_ptr<ClassDelete> p(new ClassDelete); }
  target = nullptr;
  if (guard) {
    *(int*)nullptr = 1;
  }
}

void shared_ptr_from_new_runs_deallocation_bad() {
  int guard = 0;
  target = &guard;
  { std::shared_ptr<ClassDelete> p(new ClassDelete); }
  target = nullptr;
  if (guard) {
    *(int*)nullptr = 1;
  }
}

void make_shared_keeps_class_deallocation_out_ok() {
  int guard = 0;
  target = &guard;
  { auto p = std::make_shared<ClassDelete>(); }
  target = nullptr;
  if (guard) {
    *(int*)nullptr = 1;
  }
}

void allocate_shared_keeps_class_deallocation_out_ok() {
  int guard = 0;
  target = &guard;
  { auto p = std::allocate_shared<ClassDelete>(std::allocator<ClassDelete>{}); }
  target = nullptr;
  if (guard) {
    *(int*)nullptr = 1;
  }
}

struct GlobalDeleter {
  void operator()(ClassDelete* p) const { ::delete p; }
};

void custom_unique_deleter_ok() {
  int guard = 0;
  target = &guard;
  { std::unique_ptr<ClassDelete, GlobalDeleter> p(new ClassDelete); }
  target = nullptr;
  if (guard) {
    *(int*)nullptr = 1;
  }
}

void custom_shared_deleter_ok() {
  int guard = 0;
  target = &guard;
  { std::shared_ptr<ClassDelete> p(new ClassDelete, GlobalDeleter{}); }
  target = nullptr;
  if (guard) {
    *(int*)nullptr = 1;
  }
}

// A direct call to the global deallocation function releases the storage.
void use_after_global_operator_delete_bad() {
  int* p = static_cast<int*>(::operator new(sizeof(int)));
  ::operator delete(p);
  *p = 1;
}

} // namespace class_deallocation_effect
