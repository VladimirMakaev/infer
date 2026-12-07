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

// Known false positives and a false negative. A delete expression on a class that declares its
// own deallocation function (operator delete, here or in a base class) runs that function after
// the destructor, but the function here copies the object out of its storage with memcpy into a
// Fields object, which the analysis does not relate to the Owner's fields member. So what it
// releases is still reported as leaked (the FP_ rows), and what it writes is not seen (the FN_
// row); see class_deallocation_effect.cpp for functions that use the object directly. The _bad
// control, a class without one, must keep its leak.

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

void FN_class_delete_writes_guard_bad() {
  int value = 0;
  auto* owner = new Owner{{&value, nullptr, nullptr}};
  delete owner;
  if (value != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void FP_class_delete_frees_buffer_ok() {
  auto* owner = new Owner{{nullptr, std::malloc(8), nullptr}};
  delete owner;
}

void FP_class_delete_closes_file_ok(const char* path) {
  auto* owner = new Owner{{nullptr, nullptr, std::fopen(path, "r")}};
  delete owner;
}

void FP_unique_ptr_class_delete_frees_buffer_ok() {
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

void FP_base_class_delete_frees_buffer_ok() {
  auto* owner = new DerivedOwner;
  owner->fields = {nullptr, std::malloc(8), nullptr};
  delete owner;
}

void FP_base_class_unique_ptr_frees_buffer_ok() {
  std::unique_ptr<DerivedOwner> owner(new DerivedOwner);
  owner->fields = {nullptr, std::malloc(8), nullptr};
}

} // namespace class_deallocation_function
