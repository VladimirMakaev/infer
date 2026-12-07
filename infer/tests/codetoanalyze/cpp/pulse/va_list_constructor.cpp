/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <cstdarg>
#include <cstdlib>
#include <new>

// In C++, declaring a `va_list` default-constructs the record that clang
// declares itself for `va_list` on the target (`__va_list_tag` on x86-64). That
// constructor is implicit and trivial: it leaves the record uninitialized and
// touches no other memory. See va_list_constructor_lookalikes.cpp for records
// of the same names that are not clang's.

namespace va_list_constructor {

int* first_pointer(int n, ...) {
  va_list args;
  va_start(args, n);
  int* p = va_arg(args, int*);
  va_end(args);
  return p;
}

int first_pointer_null_bad() {
  int* null = nullptr;
  return *first_pointer(1, null);
}

int first_pointer_ok() {
  int x = 0;
  return *first_pointer(1, &x);
}

// the copy keeps the position of [args] at the time of the copy
int* first_pointer_through_copy(int n, ...) {
  va_list args;
  va_start(args, n);
  va_list copy;
  va_copy(copy, args);
  va_arg(args, int*);
  int* p = va_arg(copy, int*);
  va_end(copy);
  va_end(args);
  return p;
}

int copy_reads_first_null_bad() {
  int* null = nullptr;
  int x = 0;
  return *first_pointer_through_copy(2, null, &x);
}

int copy_reads_first_ok() {
  int* null = nullptr;
  int x = 0;
  return *first_pointer_through_copy(2, &x, null);
}

// the constructor runs in every iteration
int* last_pointer_in_loop(int n, ...) {
  int* p = nullptr;
  for (int i = 0; i < 2; i++) {
    va_list args;
    va_start(args, n);
    p = va_arg(args, int*);
    va_end(args);
  }
  return p;
}

int loop_null_bad() {
  int* null = nullptr;
  return *last_pointer_in_loop(1, null);
}

int loop_ok() {
  int x = 0;
  return *last_pointer_in_loop(1, &x);
}

// va_arg on a va_list that va_start never initialized is undefined. Pulse has
// no uninitialized state for the record to report, but the constructor must not
// start the list either: if it did, this would read the null argument.
int* pointer_without_start(int n, ...) {
  va_list args;
  int* p = va_arg(args, int*);
  return p;
}

int FN_read_without_start_bad() {
  int* null = nullptr;
  return *pointer_without_start(1, null);
}

// constructing a va_list does not take ownership of its storage
void new_va_list_leak_bad() { auto* list = new va_list; }

void new_va_list_deleted_ok() {
  auto* list = new va_list;
  delete[] list;
}

void constructed_in_malloc_buffer_leak_bad() {
  void* buffer = std::malloc(sizeof(va_list));
  if (buffer == nullptr) {
    return;
  }
  auto* list = new (buffer) va_list;
}

void constructed_in_malloc_buffer_freed_ok() {
  void* buffer = std::malloc(sizeof(va_list));
  if (buffer == nullptr) {
    return;
  }
  auto* list = new (buffer) va_list;
  std::free(list);
}

struct Args {
  va_list list;
  int count;
  Args() {}
};

// the constructor of the member does not initialize its neighbour
int uninitialized_neighbour_bad() {
  Args a;
  return a.count;
}

void start_after_delete_bad(int n, ...) {
  Args* a = new Args;
  delete a;
  va_start(a->list, n);
}

int start_in_member_ok(int n, ...) {
  Args* a = new Args;
  va_start(a->list, n);
  int x = va_arg(a->list, int);
  va_end(a->list);
  delete a;
  return x;
}

} // namespace va_list_constructor
