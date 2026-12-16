/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <initializer_list>
#include <vector>

namespace vector_initializer_list_size {

int* first_or_null(std::vector<int>& v) { return v.empty() ? nullptr : &v[0]; }

// A vector built from a list parameter has the size the caller's list has.
std::size_t size_from_list(std::initializer_list<int> list) {
  std::vector<int> v(list);
  return v.size();
}

int size_from_list_ok() {
  if (size_from_list({1, 2, 3}) == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int size_from_list_bad() {
  if (size_from_list({1, 2, 3}) == 3) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int size_from_empty_list_bad() {
  if (size_from_list(std::initializer_list<int>{}) == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int first_from_list(std::initializer_list<int> list) {
  std::vector<int> v(list);
  if (list.size() == 0) {
    return 0;
  }
  return *first_or_null(v);
}

int first_from_list_ok() { return first_from_list({1, 2, 3}); }

// A list returned by an unknown function goes straight into the constructor.
std::initializer_list<int> unknown_list();

int nonempty_from_unknown_list_bad() {
  std::vector<int> v(unknown_list());
  if (!v.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// Lists whose size is known where the vector is built.
int first_from_literal_list_ok() {
  std::vector<int> v{1, 2, 3};
  return *first_or_null(v);
}

int literal_list_size_bad() {
  std::vector<int> v{1, 2, 3};
  if (v.size() == 3) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int first_from_empty_list_bad() {
  std::initializer_list<int> empty{};
  std::vector<int> v(empty);
  return *first_or_null(v);
}

int null_container_bad() {
  std::vector<int>* v = nullptr;
  return *first_or_null(*v);
}

} // namespace vector_initializer_list_size
