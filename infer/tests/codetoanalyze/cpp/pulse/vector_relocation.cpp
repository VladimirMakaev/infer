/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdlib>
#include <vector>

// A reallocation moves the elements into the new buffer: what they own stays owned by the
// vector, while references into the old buffer are invalidated.
namespace vector_relocation {

struct Owner {
  char* p;
  explicit Owner(size_t n) : p(static_cast<char*>(malloc(n))) {}
  Owner(Owner&& o) noexcept : p(o.p) { o.p = nullptr; }
  Owner& operator=(Owner&& o) noexcept {
    free(p);
    p = o.p;
    o.p = nullptr;
    return *this;
  }
  Owner(const Owner&) = delete;
  Owner& operator=(const Owner&) = delete;
  ~Owner() { free(p); }
};

void push_back_owners_ok() {
  std::vector<Owner> v;
  v.push_back(Owner(8));
  v.push_back(Owner(8));
}

void push_back_owners_into_param_ok(std::vector<Owner>& v) {
  v.push_back(Owner(8));
  v.push_back(Owner(8));
}

void push_back_pointers_into_param_ok(std::vector<char*>& v) {
  v.push_back(static_cast<char*>(malloc(8)));
  v.push_back(static_cast<char*>(malloc(8)));
}

void emplace_back_owners_ok() {
  std::vector<Owner> v;
  v.emplace_back(size_t(8));
  v.emplace_back(size_t(8));
}

void push_back_pointers_freed_ok() {
  std::vector<char*> v;
  v.push_back(static_cast<char*>(malloc(8)));
  v.push_back(static_cast<char*>(malloc(8)));
  for (size_t i = 0; i < v.size(); i++) {
    free(v[i]);
  }
}

void reserve_owner_ok() {
  std::vector<Owner> v;
  v.push_back(Owner(8));
  v.reserve(16);
}

void resize_pointer_freed_ok() {
  std::vector<char*> v;
  v.push_back(static_cast<char*>(malloc(8)));
  v.resize(4);
  free(v[0]);
}

void shrink_to_fit_pointer_freed_ok() {
  std::vector<char*> v;
  v.push_back(static_cast<char*>(malloc(8)));
  v.shrink_to_fit();
  free(v[0]);
}

// the copies a fill constructor wrote are relocated too
void fill_then_push_back_freed_ok() {
  char* p = static_cast<char*>(malloc(8));
  std::vector<char*> v(1, p);
  v.push_back(nullptr);
  free(v[0]);
}

std::vector<char*> fill_many_then_push_back_ok() {
  char* p = static_cast<char*>(malloc(8));
  std::vector<char*> v(16, p);
  v.push_back(nullptr);
  return v;
}

// a shrink keeps the buffer; the next growth relocates what is left
void shrink_then_grow_freed_ok() {
  std::vector<char*> v;
  v.push_back(static_cast<char*>(malloc(8)));
  v.push_back(nullptr);
  v.resize(1);
  v.push_back(nullptr);
  free(v[0]);
}

void push_owner(std::vector<Owner>& v) { v.push_back(Owner(8)); }

// FP: a growth inside a callee builds the new buffer from the elements the callee touched, so the
// owner the caller pushed before the call is not in the summary's buffer and looks leaked
void FP_push_back_owner_then_callee_ok() {
  std::vector<Owner> v;
  v.push_back(Owner(8));
  push_owner(v);
}

// FP: a buffer with more than 8 elements is not relocated, which bounds the cost of a long run of
// insertions: the tenth push_back forgets the owners pushed before it
void FP_push_back_ten_owners_ok() {
  std::vector<Owner> v;
  v.push_back(Owner(8));
  v.push_back(Owner(8));
  v.push_back(Owner(8));
  v.push_back(Owner(8));
  v.push_back(Owner(8));
  v.push_back(Owner(8));
  v.push_back(Owner(8));
  v.push_back(Owner(8));
  v.push_back(Owner(8));
  v.push_back(Owner(8));
}

// up to the bound the owners are kept
void push_back_nine_owners_ok() {
  std::vector<Owner> v;
  v.push_back(Owner(8));
  v.push_back(Owner(8));
  v.push_back(Owner(8));
  v.push_back(Owner(8));
  v.push_back(Owner(8));
  v.push_back(Owner(8));
  v.push_back(Owner(8));
  v.push_back(Owner(8));
  v.push_back(Owner(8));
}

// ---- true positives ----

// the relocated element keeps its value
int relocated_null_element_bad() {
  int x = 0;
  std::vector<int*> v;
  v.push_back(nullptr);
  v.push_back(&x);
  return *v[0];
}

// the vector does not free the raw pointers it holds
void push_back_pointers_leak_bad() {
  std::vector<char*> v;
  v.push_back(static_cast<char*>(malloc(8)));
  v.push_back(static_cast<char*>(malloc(8)));
}

// a relocated copy of a fill constructor's value is not freed by the vector either
void fill_then_push_back_leak_bad() {
  char* p = static_cast<char*>(malloc(8));
  std::vector<char*> v(1, p);
  v.push_back(nullptr);
}

// clear() and assign() destroy the elements: the raw pointers are lost
void clear_pointer_leak_bad(std::vector<char*>& v) {
  v.push_back(static_cast<char*>(malloc(8)));
  v.clear();
}

void assign_pointer_leak_bad(std::vector<char*>& v) {
  v.push_back(static_cast<char*>(malloc(8)));
  v.assign(2, nullptr);
}

// a reference into the old buffer is invalidated
int reference_after_push_back_bad() {
  std::vector<int> v;
  v.push_back(1);
  int& r = v[0];
  v.push_back(2);
  return r;
}

int reference_after_reserve_bad() {
  std::vector<int> v;
  v.push_back(1);
  int& r = v[0];
  v.reserve(16);
  return r;
}

// an element a shrink removed is not brought back by the next growth
int shrink_then_grow_removed_bad() {
  std::vector<int> v(2);
  int* removed = &v[1];
  v.resize(1);
  v.push_back(3);
  return *removed;
}

} // namespace vector_relocation
