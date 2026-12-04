/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <cstdio>
#include <cstdlib>
#include <new>

namespace destroying_delete {

struct Fields {
  int* output;
  void* buffer;
  std::FILE* file;
  ~Fields() {}
};

// A destroying operator delete runs instead of the destructor and the global deallocation.
struct Owner {
  Fields fields;
  ~Owner() {}
  static void operator delete(Owner* owner, std::destroying_delete_t) noexcept {
    if (owner->fields.output != nullptr) {
      *owner->fields.output = 1;
    }
    if (owner->fields.buffer != nullptr) {
      std::free(owner->fields.buffer);
    }
    if (owner->fields.file != nullptr) {
      std::fclose(owner->fields.file);
    }
    owner->~Owner();
    ::operator delete(owner);
  }
};

void destroying_delete_writes_guard_bad() {
  int value = 0;
  auto* owner = new Owner{{&value, nullptr, nullptr}};
  delete owner;
  if (value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void destroying_delete_frees_buffer_ok() {
  auto* owner = new Owner{{nullptr, std::malloc(8), nullptr}};
  delete owner;
}

void destroying_delete_closes_file_ok(const char* path) {
  auto* owner = new Owner{{nullptr, nullptr, std::fopen(path, "r")}};
  delete owner;
}

} // namespace destroying_delete
