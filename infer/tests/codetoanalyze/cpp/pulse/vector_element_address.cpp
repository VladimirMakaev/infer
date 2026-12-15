/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <vector>

namespace vector_element_address {

int subscript_ok(std::vector<int>& v) {
  if (!v.empty()) {
    int* p = &v[0];
    return *p;
  }
  return 0;
}

int at_ok(std::vector<int>& v) {
  if (!v.empty()) {
    int* p = &v.at(0);
    return *p;
  }
  return 0;
}

int front_ok(std::vector<int>& v) {
  if (!v.empty()) {
    int* p = &v.front();
    return *p;
  }
  return 0;
}

int back_ok(std::vector<int>& v) {
  if (!v.empty()) {
    int* p = &v.back();
    return *p;
  }
  return 0;
}

// A valid element reference cannot supply a null address.
int null_subscript_address_ok(std::vector<int>& v) {
  if (!v.empty()) {
    int* p = &v[0];
    if (p == nullptr) {
      return *p;
    }
  }
  return 0;
}

int null_at_address_ok(std::vector<int>& v) {
  if (!v.empty()) {
    int* p = &v.at(0);
    if (p == nullptr) {
      return *p;
    }
  }
  return 0;
}

int null_front_address_ok(std::vector<int>& v) {
  if (!v.empty()) {
    int* p = &v.front();
    if (p == nullptr) {
      return *p;
    }
  }
  return 0;
}

int null_back_address_ok(std::vector<int>& v) {
  if (!v.empty()) {
    int* p = &v.back();
    if (p == nullptr) {
      return *p;
    }
  }
  return 0;
}

int null_const_subscript_address_ok(const std::vector<int>& v) {
  if (!v.empty()) {
    const int* p = &v[0];
    if (p == nullptr) {
      return *p;
    }
  }
  return 0;
}

int null_container_subscript_bad() {
  std::vector<int>* v = nullptr;
  return (*v)[0];
}

int null_container_at_bad() {
  std::vector<int>* v = nullptr;
  return v->at(0);
}

int null_container_front_bad() {
  std::vector<int>* v = nullptr;
  return v->front();
}

int null_container_back_bad() {
  std::vector<int>* v = nullptr;
  return v->back();
}

// The unguarded empty-data read is a known missed report on the baseline.
int FN_empty_data_bad() {
  std::vector<int> v;
  return *v.data();
}

int null_empty_data_bad() {
  std::vector<int> v;
  int* p = v.data();
  if (p == nullptr) {
    return *p;
  }
  return 0;
}

// A non-null element cell can hold a null pointer.
int null_element_subscript_bad() {
  std::vector<int*> v;
  v.push_back(nullptr);
  return *v[0];
}

int null_element_at_bad() {
  std::vector<int*> v;
  v.push_back(nullptr);
  return *v.at(0);
}

int null_element_front_bad() {
  std::vector<int*> v;
  v.push_back(nullptr);
  return *v.front();
}

int null_element_back_bad() {
  std::vector<int*> v;
  v.push_back(nullptr);
  return *v.back();
}

int invalidated_element_bad() {
  std::vector<int> v;
  v.push_back(7);
  int* p = &v[0];
  v.clear();
  return *p;
}

// Returning false from a bool specialization must remain possible.
int false_front_control_bad(std::vector<bool>& v) {
  if (!v.empty() && !v.front()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int false_back_control_bad(std::vector<bool>& v) {
  if (!v.empty() && !v.back()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// A check made in a callee, and a null returned from the checked branch, open
// no null path.
bool is_null(const int* p) { return p == nullptr; }

int checked_in_callee_ok(std::vector<int>& v) {
  if (!v.empty()) {
    int* p = &v[0];
    if (is_null(p)) {
      return *p;
    }
  }
  return 0;
}

int* first_checked(std::vector<int>& v) {
  int* p = &v[0];
  if (p == nullptr) {
    return nullptr;
  }
  return p;
}

int checked_null_return_ok(std::vector<int>& v) {
  if (v.empty()) {
    return 0;
  }
  return *first_checked(v);
}

} // namespace vector_element_address
