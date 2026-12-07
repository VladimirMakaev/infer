/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The constructors of std::allocator construct nothing. Their bodies are in the library headers,
// which are not translated here, and a call to an unknown constructor makes the whole state opaque,
// so the equality of two strings with the same contents was no longer known after it. The bodies of
// these constructors are now translated where they are, and a constructor without a body, such as
// one of a specialization defined elsewhere, stays an unknown call.

#include <cstdlib>
#include <memory>
#include <string>

#include "std_allocator_vendor/c++/v1/__memory/allocator.h"

namespace std_allocator_constructor {
struct Plain {};
struct Counted {};
struct FromPointer {};
struct Annotated {};
std::string* watched_string = nullptr;
std::string* vendor_watched_string = nullptr;
} // namespace std_allocator_constructor

// a program's explicit specializations are not the library's allocator, even without a field

namespace std {
template <>
struct allocator<std_allocator_constructor::Plain> {
  using value_type = std_allocator_constructor::Plain;
  allocator() noexcept; // defined elsewhere
};

template <>
struct allocator<std_allocator_constructor::Counted> {
  using value_type = std_allocator_constructor::Counted;
  allocator() noexcept { std_allocator_constructor::watched_string->push_back('!'); }
};

template <>
struct allocator<std_allocator_constructor::FromPointer> {
  using value_type = std_allocator_constructor::FromPointer;
  explicit allocator(allocator<int>* _Nonnull source) noexcept; // defined elsewhere
};

template <>
struct allocator<std_allocator_constructor::Annotated> {
  using value_type = std_allocator_constructor::Annotated;
  explicit allocator(int* _Nonnull source) noexcept {}
};
} // namespace std

namespace std_allocator_constructor {

// libc++ builds a string from a literal without an allocator: a control
int string_copy_equal_ok() {
  std::string a("key");
  std::string b(a);
  int x = 0;
  int* p = nullptr;
  if (a == b) {
    p = &x;
  }
  if (!(a == b)) {
    return 0;
  }
  b.push_back('!');
  return *p;
}

int copied_and_rebound_allocators_keep_string_equality_ok() {
  std::allocator<char> chars;
  std::allocator<char> copy(chars);
  std::allocator<int> ints(copy);
  std::allocator<char> back(ints);
  std::string a("key", back);
  std::string b(a);
  int x = 0;
  int* p = nullptr;
  if (a == b) {
    p = &x;
  }
  if (!(a == b)) {
    return 0;
  }
  b.push_back('!');
  return *p;
}

// the allocator does not make unrelated facts true or false

int null_after_allocator_bad() {
  std::allocator<int> alloc;
  int* p = nullptr;
  std::allocator<int> copy(alloc);
  return *p;
}

int deleted_backing_after_allocator_bad() {
  int* p = new int(1);
  delete p;
  std::allocator<int> alloc;
  std::allocator<char> rebound(alloc);
  return *p;
}

int* _Nullable reserve_buffer(int size);

int nullable_buffer_after_allocator_bad() {
  int* p = reserve_buffer(4);
  std::allocator<int> alloc;
  std::allocator<char> rebound(alloc);
  return *p;
}

int failed_malloc_after_allocator_bad() {
  int* p = static_cast<int*>(std::malloc(sizeof(int)));
  std::allocator<int> alloc;
  *p = 1;
  std::free(p);
  return 0;
}

// a class deriving from the standard allocator keeps its own fields and effects

struct Pool : std::allocator<int> {
  int* data;
  explicit Pool(int* d) : std::allocator<int>(), data(d) {}
  Pool(const Pool& other) : std::allocator<int>(other), data(other.data) {}
};

int pool_copy_keeps_data_ok() {
  int x = 1;
  Pool p(&x);
  Pool q(p);
  p.data = nullptr;
  return *q.data;
}

int pool_copy_keeps_string_equality_ok() {
  std::string a("key");
  std::string b(a);
  int x = 1;
  Pool p(&x);
  Pool q(p);
  int* r = nullptr;
  if (a == b) {
    r = &x;
  }
  if (!(a == b)) {
    return 0;
  }
  b.push_back('!');
  p.data = nullptr;
  return *r + *q.data;
}

int pool_copy_keeps_null_data_bad() {
  int x = 1;
  Pool p(nullptr);
  Pool q(p);
  p.data = &x;
  return *q.data;
}

struct ResettingAllocator : std::allocator<int> {
  explicit ResettingAllocator(int** slot) { *slot = nullptr; }
};

int resetting_allocator_effect_bad() {
  int x = 1;
  int* p = &x;
  ResettingAllocator alloc(&p);
  return *p;
}

// the specializations keep the unknown call and its checks

int specialization_constructor_may_change_string_bad() {
  std::string a("key");
  std::string b(a);
  watched_string = &b;
  std::allocator<Plain> alloc;
  watched_string = nullptr;
  if (a == b) {
    return 0;
  }
  int* p = nullptr;
  b.push_back('?');
  return *p;
}

int specialization_constructor_body_changes_string_bad() {
  std::string a("key");
  std::string b(a);
  watched_string = &b;
  std::allocator<Counted> alloc;
  watched_string = nullptr;
  if (a == b) {
    return 0;
  }
  int* p = nullptr;
  b.push_back('?');
  return *p;
}

void specialization_pointer_constructor_null_argument_bad() {
  std::allocator<int>* source = nullptr;
  std::allocator<FromPointer> alloc(source);
}

int vendored_specialization_constructor_may_change_string_bad() {
  std::string a("key");
  std::string b(a);
  vendor_watched_string = &b;
  std::allocator<VendorElement> alloc;
  vendor_watched_string = nullptr;
  if (a == b) {
    return 0;
  }
  int* p = nullptr;
  b.push_back('?');
  return *p;
}

int vendored_specialization_constructor_body_changes_string_bad() {
  std::string a("key");
  std::string b(a);
  vendor_watched_string = &b;
  std::allocator<VendorCounted> alloc;
  vendor_watched_string = nullptr;
  if (a == b) {
    return 0;
  }
  int* p = nullptr;
  b.push_back('?');
  return *p;
}

// an allocator constructor with a body checks its declared arguments, as its unknown call did

void translated_constructor_null_argument_bad() {
  int* source = nullptr;
  std::allocator<Annotated> alloc(source);
}

void translated_constructor_non_null_argument_ok() {
  int x = 0;
  std::allocator<Annotated> alloc(&x);
}

void vendored_pointer_constructor_null_argument_bad() {
  int* source = nullptr;
  std::allocator<VendorPointer> alloc(source);
}

void vendored_pointer_constructor_non_null_argument_ok() {
  int x = 0;
  std::allocator<VendorPointer> alloc(&x);
}

// constructors of the other forms stay unknown calls, which make the state opaque, as before

int FP_variadic_constructor_stays_unknown_ok() {
  std::string a("key");
  std::string b(a);
  std::allocator<VendorVariadic> alloc;
  int x = 0;
  int* p = nullptr;
  if (a == b) {
    p = &x;
  }
  if (!(a == b)) {
    return 0;
  }
  b.push_back('!');
  return *p;
}

int FP_volatile_reference_constructor_stays_unknown_ok() {
  std::string a("key");
  std::string b(a);
  std::allocator<int> ints;
  std::allocator<VendorVolatile> alloc(ints);
  int x = 0;
  int* p = nullptr;
  if (a == b) {
    p = &x;
  }
  if (!(a == b)) {
    return 0;
  }
  b.push_back('!');
  return *p;
}

} // namespace std_allocator_constructor
