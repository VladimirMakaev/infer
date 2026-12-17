/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <memory>
#include <vector>

// The count, count-value, iterator range and allocator constructors give the vector the size
// and the elements that size(), operator[] and the destructor then see.
namespace vector_constructor {

class ArgList {
 public:
  ArgList(unsigned argc, size_t len) : args_(argc + 1) {
    args_[0] = nullptr;
    for (size_t i = 0; i < argc; i++) {
      args_[i + 1] = static_cast<char*>(malloc(len));
    }
  }
  ~ArgList() {
    for (size_t i = 1; i < args_.size(); i++) {
      free(args_[i]);
    }
  }

 private:
  std::vector<char*> args_;
};

void count_member_freed_ok(unsigned argc) { ArgList a(argc, 8); }

void count_freed_ok() {
  std::vector<char*> v(2);
  v[1] = static_cast<char*>(malloc(8));
  for (size_t i = 0; i < v.size(); i++) {
    free(v[i]);
  }
}

void count_iterated_freed_ok() {
  std::vector<char*> v(2);
  v[1] = static_cast<char*>(malloc(8));
  for (char* q : v) {
    free(q);
  }
}

void count_value_freed_ok() {
  std::vector<char*> v(2, nullptr);
  v[1] = static_cast<char*>(malloc(8));
  for (size_t i = 0; i < v.size(); i++) {
    free(v[i]);
  }
}

// the vector handed back owns the value it was filled with
std::vector<char*> count_value_returned_ok() {
  return std::vector<char*>(2, static_cast<char*>(malloc(8)));
}

void range_freed_ok() {
  char* a[2] = {static_cast<char*>(malloc(8)), static_cast<char*>(malloc(8))};
  std::vector<char*> v(a, a + 2);
  for (size_t i = 0; i < v.size(); i++) {
    free(v[i]);
  }
}

void range_iterated_freed_ok() {
  char* a[2] = {static_cast<char*>(malloc(8)), static_cast<char*>(malloc(8))};
  std::vector<char*> v(a, a + 2);
  for (char* q : v) {
    free(q);
  }
}

void allocator_freed_ok() {
  std::allocator<char*> alloc;
  std::vector<char*> v(alloc);
  v.push_back(static_cast<char*>(malloc(8)));
  free(v[0]);
}

int count_size_ok() {
  std::vector<int> v(3);
  if (v.size() != 3) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int count_value_size_ok(size_t n) {
  std::vector<int> v(n, 7);
  if (v.size() != n) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int range_size_ok() {
  int a[2] = {1, 2};
  std::vector<int> v(a, a + 2);
  if (v.size() != 2) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int range_elements_ok() {
  int a[2] = {1, 2};
  std::vector<int> v(a, a + 2);
  if (v[1] != 2) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int allocator_size_ok() {
  std::allocator<int> alloc;
  std::vector<int> v(alloc);
  if (!v.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// a shrink keeps the buffer, so the elements before the new size stay valid
int count_resize_retained_ok() {
  std::vector<int> v(2);
  int* retained = &v[0];
  v.resize(1);
  return *retained;
}

int range_resize_retained_ok() {
  int a[2] = {1, 2};
  std::vector<int> v(a, a + 2);
  int* retained = &v[0];
  v.resize(1);
  return *retained;
}

int count_resize_iterate_again_ok() {
  std::vector<int> v(3);
  int sum = 0;
  for (int x : v) {
    sum += x;
  }
  v.resize(1);
  for (int x : v) {
    sum += x;
  }
  return sum;
}

struct Owner {
  char* p = nullptr;
  ~Owner() { free(p); }
};

// the removed element is destroyed
void count_resize_destroys_removed_ok() {
  std::vector<Owner> v(2);
  v[1].p = static_cast<char*>(malloc(8));
  v.resize(1);
}

// one copy of the value is left in the vector handed back
std::vector<char*> fill_pop_retains_ok() {
  char* p = static_cast<char*>(malloc(8));
  std::vector<char*> v(2, p);
  v.pop_back();
  return v;
}

// ---- true positives ----

// the vector does not free the raw pointers it holds
void count_leak_bad() {
  std::vector<char*> v(2);
  v[1] = static_cast<char*>(malloc(8));
}

void count_loop_misses_bad() {
  std::vector<char*> v(3);
  v[1] = static_cast<char*>(malloc(8));
  for (size_t i = 2; i < v.size(); i++) {
    free(v[i]);
  }
}

void count_value_leak_bad(size_t n) {
  std::vector<char*> v(n, static_cast<char*>(malloc(8)));
}

// an empty vector holds no copy of the value, so nothing owns it
std::vector<char*> count_value_zero_leak_bad() {
  char* p = static_cast<char*>(malloc(8));
  return std::vector<char*>(0, p);
}

std::vector<char*> count_value_guarded_zero_leak_bad(unsigned n) {
  if (n != 0) {
    return std::vector<char*>();
  }
  char* p = static_cast<char*>(malloc(8));
  return std::vector<char*>(n, p);
}

std::vector<char*> count_value_maybe_zero_leak_bad(size_t n) {
  char* p = static_cast<char*>(malloc(8));
  return std::vector<char*>(n, p);
}

void range_leak_bad() {
  char* a[1] = {static_cast<char*>(malloc(8))};
  std::vector<char*> v(a, a + 1);
}

int count_size_bad() {
  std::vector<int> v(3);
  if (v.size() == 3) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int range_elements_bad() {
  int a[2] = {1, 2};
  std::vector<int> v(a, a + 2);
  if (v[1] == 2) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the conversion to the element type narrows the value: 256 becomes 0
int range_narrowing_bad() {
  int a[1] = {256};
  std::vector<unsigned char> v(a, a + 1);
  if (v[0] == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the count or the length of the range is the capacity, so growing past it reallocates
int count_push_back_bad() {
  std::vector<int> v(2);
  int* p = &v[0];
  v.push_back(1);
  return *p;
}

int range_push_back_bad() {
  int a[2] = {1, 2};
  std::vector<int> v(a, a + 2);
  int* p = &v[0];
  v.push_back(3);
  return *p;
}

// a shrink invalidates the removed elements and the old end
int count_resize_removed_bad() {
  std::vector<int> v(2);
  int* removed = &v[1];
  v.resize(1);
  return *removed;
}

int range_resize_removed_bad() {
  int a[2] = {1, 2};
  std::vector<int> v(a, a + 2);
  int* removed = &v[1];
  v.resize(1);
  return *removed;
}

int count_resize_old_end_bad() {
  std::vector<int> v(2);
  auto end = v.end();
  v.resize(1);
  --end;
  return *end;
}

// removing or overwriting every copy of the value leaves it without an owner
std::vector<char*> fill_pop_leak_bad() {
  char* p = static_cast<char*>(malloc(8));
  std::vector<char*> v(1, p);
  v.pop_back();
  return v;
}

std::vector<char*> fill_overwrite_leak_bad() {
  char* p = static_cast<char*>(malloc(8));
  std::vector<char*> v(1, p);
  v[0] = nullptr;
  return v;
}

std::vector<char*> fill_resize_zero_leak_bad() {
  char* p = static_cast<char*>(malloc(8));
  std::vector<char*> v(1, p);
  v.resize(0);
  return v;
}

std::vector<char*> fill_many_resize_zero_leak_bad() {
  char* p = static_cast<char*>(malloc(8));
  std::vector<char*> v(16, p);
  v.resize(0);
  return v;
}

} // namespace vector_constructor
