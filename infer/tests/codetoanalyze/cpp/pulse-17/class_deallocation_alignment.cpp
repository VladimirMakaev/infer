/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <memory>
#include <new>

namespace class_deallocation_alignment {

// For an over-aligned class clang selects the form taking the alignment. A class declaring several
// forms is not run but approximated by an unknown effect on the object: neither form is invented.

int* flag;

struct alignas(64) IgnoreAligned {
  ~IgnoreAligned() {}
  static void operator delete(void* p) {
    *flag = 1;
    ::operator delete(p, std::align_val_t{64});
  }
  static void operator delete(void* p, std::align_val_t a) { ::operator delete(p, a); }
};

int aligned_delete_ok() {
  int guard = 0;
  flag = &guard;
  delete new IgnoreAligned;
  return guard ? *static_cast<int*>(nullptr) : 0;
}

int aligned_unique_ok() {
  int guard = 0;
  flag = &guard;
  { std::unique_ptr<IgnoreAligned> p(new IgnoreAligned); }
  return guard ? *static_cast<int*>(nullptr) : 0;
}

int aligned_shared_ok() {
  int guard = 0;
  flag = &guard;
  { std::shared_ptr<IgnoreAligned> p(new IgnoreAligned); }
  return guard ? *static_cast<int*>(nullptr) : 0;
}

struct Alias {
  int* value;
  ~Alias() = default;
};

void cleanup(int* v) {
  Alias a{v};
  (void)a;
}

struct alignas(64) WritesWhenAligned {
  int* value;
  ~WritesWhenAligned() { cleanup(value); }
  static void operator delete(void* p) { ::operator delete(p, std::align_val_t{64}); }
  static void operator delete(void* p, std::align_val_t a) {
    *flag = 1;
    ::operator delete(p, a);
  }
};

int aligned_delete_effect_bad() {
  int guard = 0;
  flag = &guard;
  delete new WritesWhenAligned{&guard};
  return guard ? *static_cast<int*>(nullptr) : 0;
}

struct Item {
  ~Item() {}
  static void operator delete[](void* p) noexcept {
    *flag = 1;
    ::operator delete[](p);
  }
};

int shared_ptr_array_runs_array_deallocation_bad() {
  int guard = 0;
  flag = &guard;
  { std::shared_ptr<Item[]> p(new Item[2]); }
  return guard ? *static_cast<int*>(nullptr) : 0;
}

} // namespace class_deallocation_alignment
