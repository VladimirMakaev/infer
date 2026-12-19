/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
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

int returned_vector_Bad() {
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

int callee_reads_by_pointer_Bad() {
  std::vector<int> v(2);
  return read_by_pointer(&v, 5);
}
