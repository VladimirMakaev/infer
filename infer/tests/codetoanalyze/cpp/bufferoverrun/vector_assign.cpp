/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <algorithm>
#include <cstddef>
#include <list>
#include <memory>
#include <string>
#include <utility>
#include <vector>

// The members that set the size of a vector wholesale: assign, resize with a
// value, the copy and move assignments, the range insert and the range
// constructor. Each one sets the size the later accesses are checked against.

int assign_count_Good() {
  std::vector<int> v;
  v.assign(4, 7);
  return v[3];
}

int assign_count_Bad() {
  std::vector<int> v;
  v.assign(4, 7);
  return v[4];
}

void assign_size_of_other_Good(const std::vector<float>& other) {
  std::vector<int> v;
  v.assign(other.size(), 0);
  for (std::size_t i = 0; i < other.size(); i++) {
    v[i] = 1;
  }
}

int assign_range_Good() {
  std::vector<int> src(5);
  std::vector<int> v;
  v.assign(src.begin(), src.end());
  return v[4];
}

int assign_range_Bad() {
  std::vector<int> src(5);
  std::vector<int> v;
  v.assign(src.begin(), src.end());
  return v[5];
}

int assign_pointer_range_Good() {
  int a[6] = {0};
  std::vector<int> v;
  v.assign(a, a + 6);
  return v[5];
}

int assign_pointer_range_Bad() {
  int a[6] = {0};
  std::vector<int> v;
  v.assign(a, a + 6);
  return v[6];
}

bool resize_value_Good() {
  std::vector<int*> v;
  v.resize(3, nullptr);
  return v[2] == nullptr;
}

bool resize_value_Bad() {
  std::vector<int*> v;
  v.resize(3, nullptr);
  return v[3] == nullptr;
}

int copy_assign_Good() {
  std::vector<int> src(5);
  std::vector<int> v;
  v = src;
  return v[4];
}

int copy_assign_Bad() {
  std::vector<int> src(5);
  std::vector<int> v;
  v = src;
  return v[5];
}

int copy_assign_from_parameter_Good(const std::vector<int>& src) {
  std::vector<int> v;
  v = src;
  if (v.size() > 2) {
    return v[2];
  }
  return 0;
}

int move_assign_Good() {
  std::vector<int> v;
  v = std::vector<int>(5);
  return v[4];
}

int move_assign_Bad() {
  std::vector<int> v;
  v = std::vector<int>(5);
  return v[5];
}

int range_insert_Good() {
  std::vector<int> src(5);
  std::vector<int> v(2);
  v.insert(v.end(), src.begin(), src.end());
  return v[6];
}

int range_insert_Bad() {
  std::vector<int> src(5);
  std::vector<int> v(2);
  v.insert(v.end(), src.begin(), src.end());
  return v[7];
}

int range_insert_pointer_Bad() {
  int a[3] = {0};
  std::vector<int> v;
  v.insert(v.end(), a, a + 3);
  return v[3];
}

int range_constructor_Good() {
  std::vector<int> src(5);
  std::vector<int> v(src.begin(), src.end());
  return v[4];
}

int range_constructor_Bad() {
  std::vector<int> src(5);
  std::vector<int> v(src.begin(), src.end());
  return v[5];
}

int range_constructor_pointer_Bad() {
  int a[4] = {0};
  std::vector<int> v(a, a + 4);
  return v[4];
}

int range_constructor_from_parameter_Good(const std::vector<int>& src) {
  std::vector<int> v(src.begin(), src.end());
  if (v.empty()) {
    return 0;
  }
  return v[0];
}

// the count and value constructor with an explicit allocator argument
int count_value_allocator_Good() {
  std::vector<int> v(5, 1, std::allocator<int>());
  return v[4];
}

int count_value_allocator_Bad() {
  std::vector<int> v(5, 1, std::allocator<int>());
  return v[5];
}

struct VectorHolder {
  std::vector<int> v_;

  int member_assign_Good() {
    v_.assign(3, 0);
    return v_[2];
  }

  int member_assign_Bad() {
    v_.assign(3, 0);
    return v_[3];
  }
};

// The models cannot measure these ranges: the size is unknown, and an access
// past it is only reported as BUFFER_OVERRUN_U5, as after an unknown call.
int list_range_unknown(std::list<int>& l) {
  std::vector<int> v;
  v.assign(l.begin(), l.end());
  return v[2];
}

int string_range_unknown(const std::string& s) {
  std::vector<char> v(s.begin(), s.end());
  return v[2];
}

// reserve does not change the size, and neither does copying through begin(),
// so this reads an empty vector
int reserve_then_copy_n_Bad(const int* src) {
  std::vector<int> v;
  v.reserve(4);
  std::copy_n(src, 4, v.begin());
  return v[1];
}
