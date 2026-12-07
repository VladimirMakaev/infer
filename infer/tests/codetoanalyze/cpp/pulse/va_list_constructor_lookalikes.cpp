/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <cstdarg>
#include <cstdlib>
#include <new>

// Records with the names clang uses for its own `va_list` record, but declared
// in the program, with real constructors: their constructors run as usual, and
// a `va_list` in the same file is still clang's record, which runs none of them.

static int initialized = 7;
static int* global;

struct __va_list_tag {
  int* ptr;
  __va_list_tag() : ptr(nullptr) { global = &initialized; }
};

namespace std {
struct __va_list {
  int* ptr;
  __va_list() : ptr(nullptr) {}
};
} // namespace std

namespace va_list_constructor_lookalikes {

struct __va_list_tag {
  int* ptr;
  __va_list_tag() : ptr(nullptr) {}
};

int global_lookalike_bad() {
  ::__va_list_tag record;
  return *record.ptr;
}

int global_lookalike_sets_global_ok() {
  global = nullptr;
  ::__va_list_tag record;
  return *global;
}

int std_lookalike_bad() {
  std::__va_list record;
  return *record.ptr;
}

int namespaced_lookalike_bad() {
  __va_list_tag record;
  return *record.ptr;
}

int va_list_does_not_run_lookalike_bad(int n, ...) {
  global = nullptr;
  va_list args;
  va_start(args, n);
  va_end(args);
  return *global;
}

void va_list_in_malloc_buffer_leak_bad() {
  void* buffer = std::malloc(sizeof(va_list));
  if (buffer == nullptr) {
    return;
  }
  auto* list = new (buffer) va_list;
}

} // namespace va_list_constructor_lookalikes
