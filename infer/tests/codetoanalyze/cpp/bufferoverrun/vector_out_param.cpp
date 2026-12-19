/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <new>
#include <string>
#include <utility>
#include <vector>

// A vector reached through a pointer or a reference is the same vector as the
// local it points to: a size a callee writes through a pointer or a reference
// parameter is the size the caller reads.

void fill_two(std::vector<int>* out) {
  out->push_back(1);
  out->push_back(2);
}

void fill_two_by_reference(std::vector<int>& out) {
  out.push_back(1);
  out.push_back(2);
}

std::vector<int> make_two() {
  std::vector<int> v;
  v.push_back(1);
  v.push_back(2);
  return v;
}

int pointer_out_param_Good() {
  std::vector<int> r;
  fill_two(&r);
  return r[1];
}

int pointer_out_param_Bad() {
  std::vector<int> r;
  fill_two(&r);
  return r[2];
}

int reference_out_param_Good() {
  std::vector<int> r;
  fill_two_by_reference(r);
  return r[1];
}

int reference_out_param_Bad() {
  std::vector<int> r;
  fill_two_by_reference(r);
  return r[2];
}

int presized_out_param_Good() {
  std::vector<int> r(1);
  fill_two(&r);
  return r[2];
}

int presized_out_param_Bad() {
  std::vector<int> r(1);
  fill_two(&r);
  return r[3];
}

int returned_vector_Good() {
  std::vector<int> r = make_two();
  return r[1];
}

// before C++17 the returned vector is moved to r, and the elements of a copy
// are unknown
int FN_returned_vector_Bad() {
  std::vector<int> r = make_two();
  return r[2];
}

int heap_out_param_Good() {
  std::vector<int>* r = new std::vector<int>();
  fill_two(r);
  int x = (*r)[1];
  delete r;
  return x;
}

int heap_out_param_Bad() {
  std::vector<int>* r = new std::vector<int>();
  fill_two(r);
  int x = (*r)[2];
  delete r;
  return x;
}

int local_reference_Good() {
  std::vector<int> v(2);
  std::vector<int>& alias = v;
  return alias[1];
}

int local_reference_Bad() {
  std::vector<int> v(2);
  std::vector<int>& alias = v;
  return alias[2];
}

int local_pointer_Good() {
  std::vector<int> v(2);
  std::vector<int>* p = &v;
  return (*p)[1];
}

int local_pointer_Bad() {
  std::vector<int> v(2);
  std::vector<int>* p = &v;
  return (*p)[2];
}

struct VectorField {
  std::vector<int> v;
};

std::vector<int>& field_of(VectorField& s) { return s.v; }

int returned_reference_Good() {
  VectorField s;
  s.v.resize(2);
  return field_of(s)[1];
}

int returned_reference_Bad() {
  VectorField s;
  s.v.resize(2);
  return field_of(s)[2];
}

int member_through_pointer_Good() {
  VectorField s;
  s.v.resize(2);
  VectorField* p = &s;
  return p->v[1];
}

int member_through_pointer_Bad() {
  VectorField s;
  s.v.resize(2);
  VectorField* p = &s;
  return p->v[2];
}

int read_by_reference(const std::vector<int>& r, int i) { return r[i]; }

int read_by_pointer(const std::vector<int>* p, int i) { return (*p)[i]; }

int callee_reads_by_reference_Good() {
  std::vector<int> v(2);
  return read_by_reference(v, 1);
}

int callee_reads_by_reference_Bad() {
  std::vector<int> v(2);
  return read_by_reference(v, 5);
}

int callee_reads_by_pointer_Good() {
  std::vector<int> v(2);
  return read_by_pointer(&v, 1);
}

int callee_reads_by_pointer_Bad() {
  std::vector<int> v(2);
  return read_by_pointer(&v, 5);
}

// The elements of a copy are unknown, as they were before the elements were
// kept on the vector: the size of its source may no longer be current, and the
// size of a string counts its terminator.
void shrink_somehow(std::vector<int>& v);

int copy_of_shrunk_vector_Bad() {
  std::vector<int> src(4);
  shrink_somehow(src);
  std::vector<int> copy(src);
  if (copy.size() == 1) {
    int a[1] = {0};
    return a[1];
  }
  return 0;
}

int move_constructed_Good() {
  std::vector<int> v(3);
  std::vector<int> w(std::move(v));
  return w[2];
}

int copy_with_allocator_Good() {
  std::vector<int> a(5);
  std::vector<int> v(a, std::allocator<int>());
  return v[4];
}

// the length of the copy is unknown
int FN_copy_with_allocator_Bad() {
  std::vector<int> a(5);
  std::vector<int> v(a, std::allocator<int>());
  return v[5];
}

// A copy does not share the elements of its source: an element added to the
// copy is not one of the source's.
int copy_then_push_back_keeps_source_Good() {
  std::vector<int> src{0};
  std::vector<int> copy(src);
  copy.push_back(1);
  int a[1] = {0};
  return a[src[0]];
}

int copy_then_push_back_keeps_source_Bad() {
  std::vector<int> src(1);
  std::vector<int> copy(src);
  copy.push_back(1);
  return src[1];
}

int copied_string_length_Bad() {
  std::string s("ab");
  std::string copy(s);
  std::vector<int> v(copy.size());
  return v[2];
}

// the unknown length of the copy does not prove this access in bounds
int FP_copied_string_length_Good() {
  std::string s("ab");
  std::string copy(s);
  std::vector<int> v(copy.size());
  return v[1];
}

// A vector constructed again in the storage of a destroyed one has the elements
// of the last construction only. Vectors in the elements of one array keep
// their own elements.
int construct_in_storage_Good() {
  alignas(std::vector<int>) char storage[sizeof(std::vector<int>)];
  std::vector<int>* v = new (storage) std::vector<int>{7};
  return (*v)[0];
}

int construct_again_in_storage_Good() {
  alignas(std::vector<int>) char storage[sizeof(std::vector<int>)];
  std::vector<int>* v = new (storage) std::vector<int>();
  v->~vector();
  v = new (storage) std::vector<int>{7};
  return (*v)[0];
}

int construct_again_in_storage_Bad() {
  alignas(std::vector<int>) char storage[sizeof(std::vector<int>)];
  std::vector<int>* v = new (storage) std::vector<int>();
  v->~vector();
  v = new (storage) std::vector<int>{7};
  return (*v)[1];
}

int construct_in_array_keeps_first_Bad() {
  alignas(std::vector<int>) char storage[2 * sizeof(std::vector<int>)];
  std::vector<int>* arr = reinterpret_cast<std::vector<int>*>(storage);
  new (&arr[0]) std::vector<int>(1);
  new (&arr[1]) std::vector<int>(10);
  return arr[0][5];
}
