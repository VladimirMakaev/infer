/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <algorithm>
#include <cstddef>
#include <iterator>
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

int assign_reverse_range_Bad() {
  std::vector<int> src(3);
  std::vector<int> v;
  v.assign(src.rbegin(), src.rend());
  return v[3];
}

int assign_empty_range_Bad() {
  std::vector<int> src;
  std::vector<int> v(2);
  v.assign(src.begin(), src.end());
  return v[0];
}

int assign_empty_reverse_range_Bad() {
  std::vector<int> src;
  std::vector<int> v(2);
  v.assign(src.rbegin(), src.rend());
  return v[2];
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

// the range is one of two arrays, of one or four elements
int range_of_two_arrays_Good(bool pick) {
  int one[1] = {0};
  int many[4] = {0};
  const int* first = pick ? one : many;
  const int* last = pick ? one + 1 : many + 4;
  std::vector<int> v(first, last);
  return v[0];
}

int range_of_two_arrays_Bad(bool pick) {
  int one[1] = {0};
  int many[4] = {0};
  const int* first = pick ? one : many;
  const int* last = pick ? one + 1 : many + 4;
  std::vector<int> v(first, last);
  return v[1];
}

// one of the two ranges is a scalar, which the length of the array range does
// not cover: the range is not measured
int range_of_scalar_or_array_Bad(bool pick) {
  int x = 0;
  int a[4] = {0};
  int* first = pick ? a : &x;
  int* last = pick ? a + 4 : &x + 1;
  std::vector<int> v(1);
  v.assign(first, last);
  return v[1];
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

int resize_shrink_Bad() {
  std::vector<int> v(4);
  v.resize(2, 0);
  return v[2];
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

int self_copy_assign_Good() {
  std::vector<int> v(2);
  std::vector<int>& alias = v;
  v = alias;
  return v[1];
}

int self_copy_assign_Bad() {
  std::vector<int> v(2);
  std::vector<int>& alias = v;
  v = alias;
  return v[2];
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

// a vector moved from may be left empty
int move_assign_source_empty_Bad() {
  std::vector<int> src(3), dst(1);
  dst = std::move(src);
  if (src.empty()) {
    return dst[3];
  }
  return 0;
}

int move_assign_source_smaller_Bad() {
  std::vector<int> src(3), dst(1);
  dst = std::move(src);
  if (src.size() < dst.size()) {
    return dst[3];
  }
  return 0;
}

bool move_assign_source_resize_Good() {
  std::vector<int> src(3), dst(1);
  dst = std::move(src);
  src.resize(2, 0);
  return src[1] == dst[2];
}

int self_move_assign_Good() {
  std::vector<int> v(2);
  v = std::move(v);
  if (v.empty()) {
    return 0;
  }
  return v[v.size() - 1];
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

// The elements may now hold the values written: each guard below can hold.
int range_insert_value_Good() {
  std::vector<int> v{0};
  int src[1] = {1};
  v.insert(v.begin(), src, src + 1);
  if (v[0] == 1) {
    return 0;
  }
  return 2;
}

int range_insert_value_Bad() {
  int src[1] = {1};
  std::vector<int> v{0};
  v.insert(v.begin(), src, src + 1);
  if (v[0] == 1) {
    int a[1] = {0};
    return a[1];
  }
  return 0;
}

int assign_range_value_Bad() {
  std::vector<int> src{1};
  std::vector<int> v{0};
  v.assign(src.begin(), src.end());
  if (v[0] == 1) {
    int a[1] = {0};
    return a[1];
  }
  return 0;
}

int assign_count_value_Bad() {
  std::vector<int> v{0};
  v.assign(1, 1);
  if (v[0] == 1) {
    int a[1] = {0};
    return a[1];
  }
  return 0;
}

int resize_fill_value_Bad() {
  std::vector<int> v{0};
  v.resize(2, 1);
  if (v[1] == 1) {
    int a[1] = {0};
    return a[1];
  }
  return 0;
}

int copy_assign_value_Bad() {
  std::vector<int> src{1};
  std::vector<int> v{0};
  v = src;
  if (v[0] == 1) {
    int a[1] = {0};
    return a[1];
  }
  return 0;
}

// The models cannot measure these ranges. The assignment is treated as an
// unknown call, which forgets only that the vector was empty; the insertion
// and the constructor give an unknown size, reported as BUFFER_OVERRUN_U5.
int list_range_unknown(std::list<int>& l) {
  std::vector<int> v;
  v.assign(l.begin(), l.end());
  return v[2];
}

int string_range_unknown(const std::string& s) {
  std::vector<char> v(s.begin(), s.end());
  return v[2];
}

int assign_empty_list_Bad() {
  std::list<int> src;
  std::vector<int> v(2);
  v.assign(src.begin(), src.end());
  return v[2];
}

int assign_empty_subrange_Bad(const std::vector<int>& src, int first, int last) {
  std::vector<int> v(2);
  if (first != last || first < 0 || static_cast<std::size_t>(first) > src.size()) {
    return 0;
  }
  v.assign(src.begin() + first, src.begin() + last);
  return v[2];
}

// iterators over a string of wide characters are not vector iterators
int assign_wide_string_Good() {
  std::wstring src;
  src += L"abcd";
  std::vector<wchar_t> v;
  v.assign(src.begin(), src.end());
  if (v.size() > 3) {
    return v[3];
  }
  return 0;
}

int wide_string_range_constructor_Good() {
  std::wstring src(L"abcd");
  std::vector<wchar_t> v(src.begin(), src.end());
  if (v.size() > 3) {
    return v[3];
  }
  return 0;
}

// a named iterator may have moved without its position following
int assign_advanced_iterator_Good() {
  std::vector<int> src(10);
  std::vector<int>::iterator last = src.begin();
  std::advance(last, 4);
  std::vector<int> v;
  v.assign(src.begin(), last);
  if (v.size() > 3) {
    return v[3];
  }
  return 0;
}

int insert_incremented_iterator_Good() {
  std::vector<int> src(10);
  std::vector<int>::iterator last = src.begin();
  last += 4;
  std::vector<int> v;
  v.insert(v.end(), src.begin(), last);
  if (v.size() > 3) {
    return v[3];
  }
  return 0;
}

int construct_from_found_iterator_Good() {
  std::vector<int> src(10);
  std::vector<int>::iterator it = src.begin();
  for (; it != src.end(); ++it) {
  }
  std::vector<int> v(src.begin(), it);
  if (v.size() > 9) {
    return v[9];
  }
  return 0;
}

// reserve does not change the size, and neither does copying through begin(),
// so this reads an empty vector
int reserve_then_copy_n_Bad(const int* src) {
  std::vector<int> v;
  v.reserve(4);
  std::copy_n(src, 4, v.begin());
  return v[1];
}
