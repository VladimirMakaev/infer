/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <array>
#include <cstddef>
#include <cstring>
#include <initializer_list>
#include <iterator>

namespace std_data {

int storage[64];

// null only when asked for no element, like an allocator
int* buffer_of(size_t n) { return n == 0 ? nullptr : storage; }

size_t product(const size_t* dims) {
  size_t n = 1;
  for (int i = 0; i < 2; i++) {
    n *= dims[i];
  }
  return n;
}

void std_array_ok() {
  std::array<size_t, 2> dims{2, 3};
  int* p = buffer_of(product(std::data(dims)));
  *p = 0;
}

void std_array_bad() {
  std::array<size_t, 2> dims{2, 0};
  int* p = buffer_of(product(std::data(dims)));
  *p = 0;
}

size_t capacity(const std::array<size_t, 2>& dims) {
  return product(std::data(dims));
}

void std_array_through_callee_ok() {
  std::array<size_t, 2> dims{2, 3};
  int* p = buffer_of(capacity(dims));
  *p = 0;
}

void std_array_through_callee_bad() {
  std::array<size_t, 2> dims{0, 3};
  int* p = buffer_of(capacity(dims));
  *p = 0;
}

// [operator[]] is not modelled, so writing through it havocs the array: the
// elements are not read back as the constants of the initializer
void std_array_zeroed_through_subscript_bad() {
  std::array<size_t, 2> dims{2, 3};
  dims[1] = 0;
  int* p = buffer_of(product(std::data(dims)));
  *p = 0;
}

// The const accessors are not modelled either, and what they return can still
// be written: through a cast, or a [mutable] member. The elements are not read
// back as the constants of the initializer after them.
void std_array_const_member_alias_bad() {
  std::array<int, 2> a{7, 8};
  const auto& view = a;
  const int* alias = view.data();
  if (alias != nullptr) {
    const_cast<int*>(alias)[0] = 0;
    if (std::data(view)[0] == 0) {
      int* p = nullptr;
      *p = 1;
    }
  }
}

struct MutableCell {
  mutable int value;
};

void std_array_const_front_mutable_bad() {
  const std::array<MutableCell, 1> a{{{7}}};
  const auto* alias = &a.front();
  if (alias != nullptr) {
    alias->value = 0;
    if (std::data(a)[0].value == 0) {
      int* p = nullptr;
      *p = 1;
    }
  }
}

// the [data()] of an empty [std::array] is unspecified, and [std::data] stays
// unknown there as [a.data()] does: no claim that it is null
void std_array_empty_memcpy_ok() {
  std::array<int, 0> a;
  int dst[1];
  memcpy(dst, std::data(a), 0);
}

struct alignas(64) Aligned {
  int value;
};

void over_aligned_std_array_ok() {
  std::array<Aligned, 2> a{{{1}, {2}}};
  if (std::data(a)[1].value != 2) {
    int* p = nullptr;
    *p = 1;
  }
}

// The first element reached by dereferencing the pointer [std::data] returns is
// not the cell of its element 0 in Pulse, so the inner array is unknown.
void FP_nested_std_array_ok() {
  std::array<std::array<int, 2>, 2> a{{{1, 2}, {3, 4}}};
  if (std::data(*std::data(a))[1] != 2) {
    int* p = nullptr;
    *p = 1;
  }
}

void c_array_ok() {
  size_t dims[2] = {2, 3};
  int* p = buffer_of(product(std::data(dims)));
  *p = 0;
}

void c_array_bad() {
  size_t dims[2] = {2, 0};
  int* p = buffer_of(product(std::data(dims)));
  *p = 0;
}

void initializer_list_ok() {
  std::initializer_list<size_t> dims = {2, 3};
  int* p = buffer_of(product(std::data(dims)));
  *p = 0;
}

void initializer_list_bad() {
  std::initializer_list<size_t> dims = {0, 3};
  int* p = buffer_of(product(std::data(dims)));
  *p = 0;
}

// an empty list has no elements: its [begin()] is null
int empty_initializer_list_bad() {
  std::initializer_list<int> il{};
  return *std::data(il);
}

// Any other class keeps the unknown call: the [data()] the compiler picks is
// not known here, e.g. under name hiding, cv-qualifiers or virtual dispatch.

struct Base {
  int* data() { return storage; }
};

struct Derived : Base {
  int* data(int unused = 0) { return nullptr; }
};

void hidden_base_bad() {
  Derived d;
  if (std::data(d) == nullptr) {
    int* p = nullptr;
    *p = 1;
  }
}

struct VolatileOverloads {
  int* data() { return storage; }
  int* data() volatile { return nullptr; }
};

void volatile_bad() {
  volatile VolatileOverloads d;
  if (std::data(d) == nullptr) {
    int* p = nullptr;
    *p = 1;
  }
}

struct VirtualBase {
  virtual int* data() { return storage; }
};

struct VirtualDerived : VirtualBase {
  int* data() override { return nullptr; }
};

void virtual_bad() {
  VirtualDerived d;
  VirtualBase& b = d;
  if (std::data(b) == nullptr) {
    int* p = nullptr;
    *p = 1;
  }
}

} // namespace std_data
