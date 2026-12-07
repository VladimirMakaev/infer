/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <new>

// The program replaces the global deallocation function: a delete expression of a class without
// its own runs it, also as ::delete.

namespace replaced_global_delete {

int* flag;

struct Alias {
  int* value;
  ~Alias() = default;
};

void cleanup(int* v) {
  Alias a{v};
  (void)a;
}

struct Owned {
  int* value;
  ~Owned() { cleanup(value); }
};

int qualified_global_delete_runs_replacement_bad() {
  int guard = 0;
  flag = &guard;
  ::delete new Owned{&guard};
  flag = nullptr;
  return guard ? *static_cast<int*>(nullptr) : 0;
}

int delete_runs_replacement_bad() {
  int guard = 0;
  flag = &guard;
  delete new Owned{&guard};
  flag = nullptr;
  return guard ? *static_cast<int*>(nullptr) : 0;
}

} // namespace replaced_global_delete

void* operator new(std::size_t n) {
  if (void* p = std::malloc(n ? n : 1)) {
    return p;
  }
  throw std::bad_alloc();
}

void operator delete(void* p) noexcept {
  if (replaced_global_delete::flag) {
    *replaced_global_delete::flag = 1;
  }
  std::free(p);
}
