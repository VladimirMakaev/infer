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

// A delete expression on a class that declares its own deallocation function (operator delete,
// here or in a base class) runs that function after the destructor: what it releases is not
// leaked and what it writes is seen. The _bad control, a class without one, keeps its leak.

namespace class_deallocation_function {

struct Fields {
  int* output;
  void* buffer;
  std::FILE* file;
  ~Fields() {}
};

void release(const Fields& fields) {
  if (fields.output != nullptr) {
    *fields.output = 1;
  }
  if (fields.buffer != nullptr) {
    std::free(fields.buffer);
  }
  if (fields.file != nullptr) {
    std::fclose(fields.file);
  }
}

// Deleting an Owner runs its destructor, then its own deallocation function, which releases what
// the object holds.
struct Owner {
  Fields fields;
  ~Owner() {}
  static void operator delete(void* storage) noexcept {
    Fields fields;
    std::memcpy(&fields, storage, sizeof fields);
    release(fields);
    ::operator delete(storage);
  }
};

void class_delete_writes_guard_bad() {
  int value = 0;
  auto* owner = new Owner{{&value, nullptr, nullptr}};
  delete owner;
  if (value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void class_delete_frees_buffer_ok() {
  auto* owner = new Owner{{nullptr, std::malloc(8), nullptr}};
  delete owner;
}

void class_delete_closes_file_ok(const char* path) {
  auto* owner = new Owner{{nullptr, nullptr, std::fopen(path, "r")}};
  delete owner;
}

void unique_ptr_class_delete_frees_buffer_ok() {
  std::unique_ptr<Owner> owner(new Owner{{nullptr, std::malloc(8), nullptr}});
}

// The global operator delete releases nothing the object points to.
struct PlainOwner {
  Fields fields;
  ~PlainOwner() {}
};

void global_delete_leaks_buffer_bad() {
  auto* owner = new PlainOwner{{nullptr, std::malloc(8), nullptr}};
  delete owner;
}

// The deallocation function may also come from a base class.
struct ReleasingBase {
  static void operator delete(void* storage) noexcept {
    Fields fields;
    std::memcpy(&fields, storage, sizeof fields);
    release(fields);
    ::operator delete(storage);
  }
};

struct DerivedOwner : ReleasingBase {
  Fields fields;
  ~DerivedOwner() {}
};

void base_class_delete_frees_buffer_ok() {
  auto* owner = new DerivedOwner;
  owner->fields = {nullptr, std::malloc(8), nullptr};
  delete owner;
}

void base_class_unique_ptr_frees_buffer_ok() {
  std::unique_ptr<DerivedOwner> owner(new DerivedOwner);
  owner->fields = {nullptr, std::malloc(8), nullptr};
}

} // namespace class_deallocation_function
