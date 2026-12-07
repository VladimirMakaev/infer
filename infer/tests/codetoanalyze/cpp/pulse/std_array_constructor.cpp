/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <array>
#include <cstddef>
#include <string>

// The constructors of std::array are the implicit ones of an aggregate whose
// only member is its inline storage, declared in headers that are not
// translated. Its accessors are not modelled either, so the tests read the
// storage of libc++'s std::array, __elems_, directly.

namespace std_array_constructor {

// the zeros of a value-initialization survive the default constructor that the
// frontend calls after writing them
int value_initialized_temporary_null_deref_bad() {
  return *std::array<int*, 2>().__elems_[1];
}

struct Table {
  std::array<int*, 2> slots;
  std::string name;
};

int value_initialized_member_null_deref_bad() {
  Table t = Table();
  return *t.slots.__elems_[0];
}

int value_initialized_null_deref_bad() {
  std::array<int*, 2> a{};
  return *a.__elems_[0];
}

int partially_initialized_null_deref_bad() {
  int x = 0;
  std::array<int*, 3> a = {&x};
  return *a.__elems_[2];
}

int aggregate_initialized_ok() {
  int x = 0;
  std::array<int*, 2> a = {&x, &x};
  return *a.__elems_[1];
}

// large arrays are zero-initialized by a builtin before the constructor runs
int value_initialized_large_ok() {
  auto a = std::array<int*, 64>();
  return a.__elems_[1] == nullptr;
}

struct LargeTable {
  std::array<int*, 64> slots;
  std::string name;
};

int value_initialized_large_member_ok() {
  LargeTable t = LargeTable();
  return t.slots.__elems_[5] == nullptr;
}

// the constructor changes nothing else, so what is known about a string stays
int default_initialized_string_guard_ok() {
  std::string s("guard");
  std::array<int, 2> a;
  if (s == s) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

struct Node {
  int* next;
  Node() : next(nullptr) {}
};

// the constructor of the elements is not applied, so the call stays unknown
int FP_nontrivial_default_initialized_string_guard_ok() {
  std::string s("guard");
  std::array<Node, 2> a;
  if (s == s) {
    return 0;
  }
  int* p = nullptr;
  return *p;
}

int FN_default_constructed_element_null_deref_bad() {
  std::array<Node, 2> a;
  return *a.__elems_[0].next;
}

// the storage of a std::array is not tracked as uninitialized
int FN_default_initialized_read_bad() {
  std::array<int, 2> a;
  return a.__elems_[1];
}

int default_initialized_then_written_ok() {
  std::array<int, 2> a;
  a.__elems_[0] = 1;
  a.__elems_[1] = 2;
  return a.__elems_[0] + a.__elems_[1];
}

int default_initialized_written_through_storage_pointer_ok() {
  std::array<int, 2> a;
  using Storage = int[2];
  auto p = reinterpret_cast<Storage*>(&a);
  (*p)[0] = 7;
  return a.__elems_[0];
}

int default_initialized_written_through_decayed_storage_ok() {
  std::array<int, 2> a;
  int* p = a.__elems_;
  *p = 7;
  return a.__elems_[0];
}

int default_initialized_nested_written_ok() {
  std::array<std::array<int, 2>, 2> a;
  a.__elems_[1].__elems_[0] = 7;
  return a.__elems_[1].__elems_[0];
}

int default_initialized_nested_decayed_ok() {
  std::array<std::array<int, 2>, 2> a;
  return a.__elems_[1].__elems_ != nullptr;
}

// an indeterminate unsigned char may be copied into an unsigned char
int default_initialized_byte_copied_then_overwritten_ok() {
  std::array<unsigned char, 2> a;
  unsigned char copy = a.__elems_[0];
  copy = 7;
  return copy;
}

#if __cplusplus >= 201703L
int default_initialized_std_byte_copied_then_overwritten_ok() {
  std::array<std::byte, 2> a;
  std::byte copy = a.__elems_[0];
  copy = std::byte{7};
  return std::to_integer<int>(copy);
}
#endif

void write_elements(std::array<int, 2>& a);

int default_initialized_then_written_by_unknown_ok() {
  std::array<int, 2> a;
  write_elements(a);
  return a.__elems_[0];
}

int default_initialized_then_data_ok() {
  std::array<int, 2> a;
  int* p = a.data();
  *p = 0;
  return a.__elems_[0];
}

int default_initialized_in_loop_ok(int n) {
  int sum = 0;
  for (int i = 0; i < n; i++) {
    std::array<int, 2> a;
    a.__elems_[0] = i;
    a.__elems_[1] = i;
    sum += a.__elems_[0] + a.__elems_[1];
  }
  return sum;
}

int static_storage_ok() {
  static std::array<int, 2> a;
  return a.__elems_[0];
}

int thread_storage_ok() {
  thread_local std::array<int, 2> a;
  return a.__elems_[0];
}

int default_initialized_member_written_ok() {
  Table t;
  int x = 0;
  t.slots.__elems_[0] = &x;
  return *t.slots.__elems_[0];
}

int zero_extent_ok() {
  std::array<int, 0> a;
  return static_cast<int>(a.size());
}

int copied_ok() {
  int x = 0;
  std::array<int*, 2> a = {&x, &x};
  std::array<int*, 2> b = a;
  return *b.__elems_[0];
}

} // namespace std_array_constructor
