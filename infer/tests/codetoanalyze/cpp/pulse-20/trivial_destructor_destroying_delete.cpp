/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <cstdio>
#include <cstdlib>
#include <new>

namespace trivial_destructor_destroying_delete {

struct HeldResources {
  int* output;
  void* buffer;
  std::FILE* file;
  ~HeldResources() = default;
};

// The destroying operator delete releases what the trivial member holds, then destroys the object.
struct ResourceOwner {
  HeldResources held;
  ~ResourceOwner() {}
  static void operator delete(ResourceOwner* owner, std::destroying_delete_t) noexcept {
    if (owner->held.output != nullptr) {
      *owner->held.output = 1;
    }
    if (owner->held.buffer != nullptr) {
      std::free(owner->held.buffer);
    }
    if (owner->held.file != nullptr) {
      std::fclose(owner->held.file);
    }
    owner->~ResourceOwner();
    ::operator delete(owner);
  }
};

void destroying_deallocation_sets_guard_bad() {
  int value = 0;
  auto* owner = new ResourceOwner{{&value, nullptr, nullptr}};
  delete owner;
  if (value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void destroying_deallocation_frees_buffer_ok() {
  auto* owner = new ResourceOwner{{nullptr, std::malloc(8), nullptr}};
  delete owner;
}

void destroying_deallocation_closes_file_ok(const char* path) {
  auto* owner = new ResourceOwner{{nullptr, nullptr, std::fopen(path, "r")}};
  delete owner;
}

} // namespace trivial_destructor_destroying_delete
