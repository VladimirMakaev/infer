/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <iostream>
#include <vector>
#include <memory>

struct Vector {
  std::vector<std::unique_ptr<int>> u_vector;
  std::vector<std::shared_ptr<int>> s_vector;
  int add(std::unique_ptr<int> u_ptr) {
    u_vector.push_back(std::move(u_ptr));
    return 0;
  }
  int add(std::shared_ptr<int> s_ptr) {
    s_vector.push_back(s_ptr);
    return 0;
  }
  static Vector* getInstance() {
    static Vector instance;
    return &instance;
  }
};

// missing a more precise model for vector::push_back
int push_back0_ok(int* value) {
  std::unique_ptr<int> ptr(value);
  Vector* v = Vector::getInstance();
  v->add(std::move(ptr));
  // value should not be deallocated: it is owned by the first element of
  // u_vector
  return *value;
}

// missing a more precise model for vector::push_back
int FP_push_back1_ok(int* value) {
  {
    std::shared_ptr<int> ptr(value);
    Vector* v = Vector::getInstance();
    v->add(ptr);
  }
  // value should not be deallocated: it is owned by the first element of
  // s_vector
  return *value;
}

int push_back0_bad() {
  std::vector<int> v;
  int n = 42;
  v.push_back(n);
  if (v.back() == 42) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int size0_ok() {
  std::vector<int> v;
  if (v.size() != 0) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int size1_ok() {
  std::vector<int> v;
  v.push_back(0);
  v.push_back(42);
  if (v.size() != 2) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int size2_ok() {
  std::vector<int> v;
  v.push_back(0);
  v.push_back(42);
  std::vector<int> v_copy{v};
  if (v_copy.size() != 2) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int size3_ok() {
  std::vector<int> v;
  v.push_back(0);
  std::vector<int> v_copy{v};
  v.push_back(0);
  if (v.size() != 2 || v_copy.size() != 1) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// Initializer-list metadata supplies the vector size.
int size4_ok() {
  std::vector<int> v{0, 42};
  if (v.size() != 2) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int size5_ok() {
  std::vector<int> v;
  v.push_back(0);
  v.push_back(0);
  v.pop_back();
  if (v.size() != 1) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int size0_bad() {
  std::vector<int> v;
  if (v.size() == 0) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int size1_bad() {
  std::vector<int> v;
  v.push_back(0);
  v.push_back(42);
  if (v.size() == 2) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int size2_bad() {
  std::vector<int> v;
  v.push_back(0);
  std::vector<int> v_copy{v};
  v_copy.push_back(0);
  if (v.size() == 1 && v_copy.size() == 2) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int empty0_ok() {
  std::vector<int> v;
  if (!v.empty()) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int empty1_ok() {
  std::vector<int> v;
  v.push_back(0);
  if (v.empty()) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int empty2_ok() {
  std::vector<int> v;
  v.push_back(0);
  v.pop_back();
  if (!v.empty()) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int empty0_bad() {
  std::vector<int> v;
  if (v.empty()) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

void deref_vector_element_after_push_back_bad(std::vector<int>& vec) {
  int* elt = &vec[1];
  int* y = elt;
  vec.push_back(42);
  std::cout << *y << "\n";
}

// slight variation of above, in particular use vector::at()
void deref_vector_pointer_element_after_push_back_bad(std::vector<int>* vec) {
  int* elt = &vec->at(1);
  int* y = elt;
  vec->push_back(42);
  std::cout << *y << "\n";
}

void deref_local_vector_element_after_push_back_bad() {
  std::vector<int> vec = {0, 0};
  int* elt = &vec[1];
  vec.push_back(42);
  std::cout << *elt << "\n";
}

void deref_null_local_vector_element_bad() {
  std::vector<int*> vec = {nullptr};
  std::cout << *vec[0] << "\n";
}

void two_push_back_ok(std::vector<int>& vec) {
  vec.push_back(32);
  vec.push_back(52);
}

void push_back_in_loop_ok(std::vector<int>& vec, std::vector<int>& vec_other) {
  for (const auto& i : vec_other) {
    vec.push_back(i);
  }
}

void reserve_then_push_back_ok(std::vector<int>& vec) {
  vec.reserve(vec.size() + 1);
  int* elt = &vec[1];
  vec.push_back(42);
  std::cout << *elt << "\n";
}

void reserve_too_small_bad() {
  std::vector<int> vec;
  vec.reserve(1);
  vec.push_back(32);
  int* elt = &vec[0];
  vec.push_back(52);
  std::cout << *elt << "\n";
}

void reserve_then_push_back_loop_ok(std::vector<int>& vec,
                                    std::vector<int>& vec_other) {
  vec.reserve(vec.size() + vec_other.size());
  int* elt = &vec[1];
  for (const auto& i : vec_other) {
    vec.push_back(i);
  }
  std::cout << *elt << "\n";
}

void FP_init_fill_then_push_back_ok(std::vector<int>& vec_other) {
  std::vector<int> vec(vec_other.size());
  int* elt = &vec[1];
  vec.push_back(0);
  vec.push_back(0);
  vec.push_back(0);
  vec.push_back(0);
  std::cout << *elt << "\n";
}

void push_back_loop_bad(std::vector<int>& vec_other) {
  std::vector<int> vec(2);
  int* elt = &vec[1];
  for (const auto& i : vec_other) {
    vec.push_back(i);
  }
  std::cout << *elt << "\n";
}

void reserve_bad(std::vector<int>& vec) {
  int* elt = &vec[1];
  vec.reserve(vec.size() + 1);
  std::cout << *elt << "\n";
}

void clear_bad(std::vector<int>& vec) {
  int* elt = &vec[1];
  vec.clear();
  std::cout << *elt << "\n";
}

void assign_bad(std::vector<int>& vec) {
  int* elt = &vec[1];
  vec.assign(11, 7);
  std::cout << *elt << "\n";
}

void shrink_to_fit_bad(std::vector<int>& vec) {
  int* elt = &vec[1];
  vec.shrink_to_fit();
  std::cout << *elt << "\n";
}

void insert_bad(std::vector<int>& vec) {
  int* elt = &vec[1];
  vec.insert(vec.begin(), 7);
  std::cout << *elt << "\n";
}

void emplace_bad(std::vector<int>& vec) {
  int* elt = &vec[1];
  vec.emplace(vec.begin(), 7);
  std::cout << *elt << "\n";
}

void emplace_back_bad(std::vector<int>& vec) {
  int* elt = &vec[1];
  vec.emplace_back(7);
  std::cout << *elt << "\n";
}

void emplace_no_args_bad(std::vector<int>& vec) {
  int* elt = &vec[1];
  vec.emplace(vec.begin());
  std::cout << *elt << "\n";
}

void emplace_back_no_args_bad(std::vector<int>& vec) {
  int* elt = &vec[1];
  vec.emplace_back();
  std::cout << *elt << "\n";
}

void reserve_then_emplace_back_no_args_ok(std::vector<int>& vec) {
  vec.reserve(vec.size() + 1);
  int* elt = &vec[1];
  vec.emplace_back();
  std::cout << *elt << "\n";
}

void erase_bad(std::vector<int>& vec) {
  int* elt = &vec[1];
  vec.erase(vec.begin());
  std::cout << *elt << "\n";
}

void erase_range_bad(std::vector<int>& vec) {
  int* elt = &vec[1];
  vec.erase(vec.begin(), vec.end());
  std::cout << *elt << "\n";
}

void resize_bad(std::vector<int>& vec) {
  int* elt = &vec[1];
  vec.resize(vec.size() * 2);
  std::cout << *elt << "\n";
}

void reserve_then_resize_ok(std::vector<int>& vec) {
  vec.reserve(vec.size() * 2);
  int* elt = &vec[1];
  vec.resize(vec.size() * 2, 7);
  std::cout << *elt << "\n";
}

// the position of end() is not related to the indices of the elements
void FP_erase_last_ok(std::vector<int>& vec) {
  int* elt = &vec[0];
  vec.erase(vec.end() - 1);
  std::cout << *elt << "\n";
}

// the elements before the erased range stay valid
void erase_tail_keep_front_ok(std::vector<int>& vec) {
  int& elt = vec.front();
  vec.erase(vec.begin() + 1, vec.end());
  std::cout << elt << "\n";
}

// an empty range erases nothing
void erase_empty_range_ok(std::vector<int>& vec) {
  int* elt = &vec[0];
  vec.erase(vec.end(), vec.end());
  std::cout << *elt << "\n";
}

// the size is unknown, so resize(1) may grow the vector although it has an
// element
void FP_shrinking_resize_ok(std::vector<int>& vec) {
  int* elt = &vec[0];
  vec.resize(1);
  std::cout << *elt << "\n";
}

// the size given to the constructor is not tracked
void FP_shrinking_resize_after_size_constructor_ok() {
  std::vector<int> vec(10);
  int* elts = vec.data();
  vec.resize(5);
  std::cout << elts[0] << "\n";
}

void shrinking_resize_ok() {
  std::vector<int> vec;
  vec.resize(10);
  int* elts = vec.data();
  vec.resize(5);
  std::cout << elts[0] << "\n";
}

void resize_same_size_ok(std::vector<int>& vec) {
  int* elt = &vec[1];
  vec.resize(vec.size());
  std::cout << *elt << "\n";
}

void assign_range_bad(std::vector<int>& vec, std::vector<int>& vec_other) {
  int* elt = &vec[1];
  vec.assign(vec_other.begin(), vec_other.end());
  std::cout << *elt << "\n";
}

void insert_range_bad(std::vector<int>& vec, std::vector<int>& vec_other) {
  int* elt = &vec[1];
  vec.insert(vec.begin(), vec_other.begin(), vec_other.end());
  std::cout << *elt << "\n";
}

void deref_front_after_push_back_bad(std::vector<int>& vec) {
  int& elt = vec.front();
  vec.push_back(42);
  std::cout << elt << "\n";
}

void deref_back_after_clear_bad(std::vector<int>& vec) {
  int& elt = vec.back();
  vec.clear();
  std::cout << elt << "\n";
}

void deref_data_after_push_back_bad(std::vector<int>& vec) {
  int* elts = vec.data();
  vec.push_back(42);
  std::cout << elts[1] << "\n";
}

// the invalidation is not tracked through pointer arithmetic
void FN_deref_data_offset_after_push_back_bad(std::vector<int>& vec) {
  int* elts = vec.data();
  vec.push_back(42);
  std::cout << *(elts + 1) << "\n";
}

void reserve_then_front_push_back_ok(std::vector<int>& vec) {
  vec.reserve(vec.size() + 1);
  int& elt = vec.front();
  vec.push_back(42);
  std::cout << elt << "\n";
}

void push_back_front_ok(std::vector<int>& vec) { vec.push_back(vec.front()); }

void deref_data_after_resize_ok(std::vector<int>& vec) {
  vec.resize(10);
  int* elts = vec.data();
  std::cout << elts[1] << "\n";
}

void f(int&);

void push_back_value_ok(std::vector<int>& vec) {
  int x = vec[0];
  vec.push_back(7);
  f(x);
}

void copy_front_back_then_push_back_ok(std::vector<int>& vec) {
  int x = vec.front();
  int y = vec.back();
  vec.push_back(42);
  f(x);
  f(y);
}

struct VectorA {
  int x;

  void push_back_value_field_ok(std::vector<int>& vec) {
    x = vec[0];
    vec.push_back(7);
    f(x);
  }
};

void push_back_wrapper() {
  static std::vector<int> v{};
  v.push_back(7);
}

void call_push_back_wrapper_ok() {
  push_back_wrapper();
  push_back_wrapper();
}

int emplace_back_size_ok() {
  std::vector<int> v;
  v.emplace_back(42);
  if (v.size() != 1) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int emplace_back_size_bad() {
  std::vector<int> v;
  v.emplace_back(42);
  if (v.size() == 1) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int resize_size_ok() {
  std::vector<int> v;
  v.resize(3);
  if (v.size() != 3) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int resize_size_bad() {
  std::vector<int> v;
  v.resize(3, 42);
  if (v.size() == 3) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int emplace_size_ok() {
  std::vector<int> v;
  v.emplace(v.begin(), 42);
  if (v.size() != 1) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int insert_size_ok() {
  std::vector<int> v;
  v.insert(v.begin(), 42);
  if (v.size() != 1) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int insert_size_bad() {
  std::vector<int> v;
  v.insert(v.begin(), 42);
  if (v.size() == 1) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int assign_count_size_ok() {
  std::vector<int> v;
  v.assign(3, 42);
  if (v.size() != 3) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int assign_count_size_bad() {
  std::vector<int> v;
  v.assign(3, 42);
  if (v.size() == 3) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int erase_size_ok() {
  std::vector<int> v;
  v.push_back(42);
  v.erase(v.begin());
  if (!v.empty()) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int erase_size_bad() {
  std::vector<int> v;
  v.push_back(42);
  v.erase(v.begin());
  if (v.empty()) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int insert_range_size_bad(std::vector<int>& vec_other) {
  std::vector<int> v;
  v.insert(v.end(), vec_other.begin(), vec_other.end());
  if (!v.empty()) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

void push_back_in_callee(std::vector<int>& vec) { vec.push_back(42); }

void push_back_in_nested_callee(std::vector<int>& vec) {
  push_back_in_callee(vec);
}

void clear_in_callee(std::vector<int>& vec) { vec.clear(); }

void push_back_if_in_callee(std::vector<int>& vec, bool b) {
  if (b) {
    vec.push_back(42);
  }
}

void unknown_vector_function(std::vector<int>& vec);

void push_back_then_unknown_call_in_callee(std::vector<int>& vec) {
  vec.push_back(42);
  unknown_vector_function(vec);
}

int size_in_callee(std::vector<int>& vec) { return vec.size(); }

void push_back_in_by_value_callee(std::vector<int> vec) { vec.push_back(42); }

void deref_vector_element_after_push_back_in_callee_bad(std::vector<int>& vec) {
  int* elt = &vec[1];
  push_back_in_callee(vec);
  std::cout << *elt << "\n";
}

void deref_vector_element_after_push_back_in_nested_callee_bad(
    std::vector<int>& vec) {
  int* elt = &vec[1];
  push_back_in_nested_callee(vec);
  std::cout << *elt << "\n";
}

void deref_vector_element_after_clear_in_callee_bad(std::vector<int>& vec) {
  int& elt = vec.at(1);
  clear_in_callee(vec);
  std::cout << elt << "\n";
}

void deref_local_vector_element_after_push_back_in_callee_bad() {
  std::vector<int> vec = {0, 0};
  int* elt = &vec[1];
  push_back_in_callee(vec);
  std::cout << *elt << "\n";
}

void deref_vector_element_after_push_back_if_true_in_callee_bad(
    std::vector<int>& vec) {
  int* elt = &vec[1];
  push_back_if_in_callee(vec, true);
  std::cout << *elt << "\n";
}

void deref_vector_element_after_push_back_then_unknown_call_in_callee_bad(
    std::vector<int>& vec) {
  int* elt = &vec[1];
  push_back_then_unknown_call_in_callee(vec);
  std::cout << *elt << "\n";
}

void deref_vector_element_after_push_back_if_false_in_callee_ok(
    std::vector<int>& vec) {
  int* elt = &vec[1];
  push_back_if_in_callee(vec, false);
  std::cout << *elt << "\n";
}

void deref_vector_element_after_size_in_callee_ok(std::vector<int>& vec) {
  int* elt = &vec[1];
  size_in_callee(vec);
  std::cout << *elt << "\n";
}

void deref_vector_element_after_push_back_other_in_callee_ok(
    std::vector<int>& vec, std::vector<int>& vec_other) {
  int* elt = &vec[1];
  push_back_in_callee(vec_other);
  std::cout << *elt << "\n";
}

void get_vector_element_after_push_back_in_callee_ok(std::vector<int>& vec) {
  push_back_in_callee(vec);
  int* elt = &vec[1];
  std::cout << *elt << "\n";
}

void copy_vector_element_before_push_back_in_callee_ok(std::vector<int>& vec) {
  int x = vec[1];
  push_back_in_callee(vec);
  std::cout << x << "\n";
}

void deref_vector_element_after_push_back_in_by_value_callee_ok(
    std::vector<int>& vec) {
  int* elt = &vec[1];
  push_back_in_by_value_callee(vec);
  std::cout << *elt << "\n";
}

void deref_vector_element_after_push_back_on_copy_ok(std::vector<int>& vec) {
  int* elt = &vec[1];
  std::vector<int> copy{vec};
  copy.push_back(42);
  std::cout << *elt << "\n";
}

void deref_vector_element_after_push_back_on_moved_bad(std::vector<int>& vec) {
  int* elt = &vec[1];
  std::vector<int> moved{std::move(vec)};
  moved.push_back(42);
  std::cout << *elt << "\n";
}

void deref_null_element_of_vector_copy_bad() {
  std::vector<int*> vec = {nullptr};
  std::vector<int*> copy{vec};
  std::cout << *copy[0] << "\n";
}

void reserve_then_push_back_in_callee_ok(std::vector<int>& vec) {
  vec.reserve(vec.size() + 1);
  int* elt = &vec[1];
  push_back_in_callee(vec);
  std::cout << *elt << "\n";
}

void deref_vector_element_after_reserve_then_clear_in_callee_bad(
    std::vector<int>& vec) {
  vec.reserve(vec.size() + 1);
  int* elt = &vec[1];
  clear_in_callee(vec);
  std::cout << *elt << "\n";
}

void erase_last_in_callee(std::vector<int>& vec) { vec.erase(vec.end() - 1); }

// a callee's erase invalidates the caller's elements that it does not access
void FP_erase_last_in_callee_keeps_first_ok(std::vector<int>& vec) {
  if (vec.size() < 2) {
    return;
  }
  int& first = vec[0];
  erase_last_in_callee(vec);
  std::cout << first << "\n";
}

void resize_to_one_in_callee(std::vector<int>& vec) { vec.resize(1); }

// the size is unknown, so resize(1) may grow the vector
void FP_resize_smaller_in_callee_keeps_first_ok(std::vector<int>& vec) {
  int& first = vec[0];
  resize_to_one_in_callee(vec);
  std::cout << first << "\n";
}

void erase_first_in_callee(std::vector<int>& vec) { vec.erase(vec.begin()); }

void deref_vector_element_after_erase_first_in_callee_bad(
    std::vector<int>& vec) {
  int* elt = &vec[1];
  erase_first_in_callee(vec);
  std::cout << *elt << "\n";
}

void erase_second_in_callee(std::vector<int>& vec) {
  vec.erase(vec.begin() + 1);
}

void erase_second_in_nested_callee(std::vector<int>& vec) {
  erase_second_in_callee(vec);
}

void erase_zeros_in_callee(std::vector<int>& vec) {
  for (auto it = vec.begin(); it != vec.end();) {
    if (*it == 0) {
      it = vec.erase(it);
    } else {
      ++it;
    }
  }
}

// the callee keeps the first element, which every later begin() points to
void range_for_after_erase_second_in_callee_ok(std::vector<int>& vec) {
  erase_second_in_callee(vec);
  for (int x : vec) {
    std::cout << x << "\n";
  }
}

void begin_after_erase_second_in_callee_ok(std::vector<int>& vec) {
  erase_second_in_callee(vec);
  auto it = vec.begin();
  if (it != vec.end()) {
    std::cout << *it << "\n";
  }
}

void range_for_after_erase_zeros_in_callee_ok(std::vector<int>& vec) {
  erase_zeros_in_callee(vec);
  for (int x : vec) {
    std::cout << x << "\n";
  }
}

void local_range_for_after_erase_second_in_callee_ok() {
  std::vector<int> vec = {1, 2, 3};
  erase_second_in_callee(vec);
  for (int x : vec) {
    std::cout << x << "\n";
  }
}

void range_for_after_erase_second_in_nested_callee_ok(std::vector<int>& vec) {
  erase_second_in_nested_callee(vec);
  for (int x : vec) {
    std::cout << x << "\n";
  }
}

void first_taken_before_erase_second_in_callee_ok(std::vector<int>& vec) {
  if (vec.size() < 2) {
    return;
  }
  int& first = vec[0];
  erase_second_in_callee(vec);
  std::cout << first << "\n";
}

void begin_taken_before_erase_second_in_callee_ok(std::vector<int>& vec) {
  if (vec.size() < 2) {
    return;
  }
  auto it = vec.begin();
  erase_second_in_callee(vec);
  std::cout << *it << "\n";
}

void begin_taken_before_erase_first_in_callee_bad(std::vector<int>& vec) {
  auto it = vec.begin();
  erase_first_in_callee(vec);
  std::cout << *it << "\n";
}

int read_second_then_erase_it_in_callee(std::vector<int>& vec) {
  int x = vec[1];
  vec.erase(vec.begin() + 1);
  return x;
}

// the callee invalidates the element it accessed itself
void second_taken_before_read_second_then_erase_it_bad(std::vector<int>& vec) {
  int& second = vec[1];
  read_second_then_erase_it_in_callee(vec);
  std::cout << second << "\n";
}

int read_second_then_erase_it_in_nested_callee(std::vector<int>& vec) {
  int x = vec[1];
  erase_second_in_callee(vec);
  return x;
}

void second_taken_before_read_second_then_erase_it_in_nested_callee_bad(
    std::vector<int>& vec) {
  int& second = vec[1];
  read_second_then_erase_it_in_nested_callee(vec);
  std::cout << second << "\n";
}

void erase_second_then_grow_in_callee(std::vector<int>& vec) {
  vec.erase(vec.begin() + 1);
  vec.reserve(vec.capacity() + 1);
}

void first_taken_before_erase_second_then_grow_in_callee_bad(
    std::vector<int>& vec) {
  if (vec.size() < 2) {
    return;
  }
  int& first = vec[0];
  erase_second_then_grow_in_callee(vec);
  std::cout << first << "\n";
}

void erase_second_then_shrink_in_callee(std::vector<int>& vec) {
  vec.erase(vec.begin() + 1);
  vec.resize(0);
}

void first_taken_before_erase_second_then_shrink_in_callee_bad(
    std::vector<int>& vec) {
  if (vec.size() < 2) {
    return;
  }
  int& first = vec[0];
  erase_second_then_shrink_in_callee(vec);
  std::cout << first << "\n";
}

void erase_second_then_pop_back_in_callee(std::vector<int>& vec) {
  vec.erase(vec.begin() + 1);
  vec.pop_back();
}

void first_taken_before_erase_second_then_pop_back_in_callee_bad(
    std::vector<int>& vec) {
  if (vec.size() != 2) {
    return;
  }
  int& first = vec[0];
  erase_second_then_pop_back_in_callee(vec);
  std::cout << first << "\n";
}

void local_first_taken_before_erase_second_then_pop_back_in_callee_bad() {
  std::vector<int> vec = {1, 2};
  int& first = vec[0];
  erase_second_then_pop_back_in_callee(vec);
  std::cout << first << "\n";
}

void erase_second_then_pop_back_pointer_in_callee(std::vector<int*>& vec) {
  vec.erase(vec.begin() + 1);
  vec.pop_back();
}

int* first_slot_taken_before_erase_second_then_pop_back_in_callee_bad(
    std::vector<int*>& vec) {
  if (vec.size() != 2) {
    return nullptr;
  }
  int* const& first = vec[0];
  erase_second_then_pop_back_pointer_in_callee(vec);
  return first;
}

// the callee's summary does not say which element pop_back() destroys, so the
// caller cannot tell that the first one is still there
void FP_first_taken_before_erase_second_then_pop_back_in_callee_ok(
    std::vector<int>& vec) {
  if (vec.size() < 3) {
    return;
  }
  int& first = vec[0];
  erase_second_then_pop_back_in_callee(vec);
  std::cout << first << "\n";
}

void erase_second_of_first_then_first_in_callee(
    std::vector<std::vector<int>>& vecs) {
  vecs[0].erase(vecs[0].begin() + 1);
  vecs.erase(vecs.begin());
}

// erasing the inner vector destroys its elements
void first_of_first_taken_before_erase_in_callee_bad(
    std::vector<std::vector<int>>& vecs) {
  if (vecs.size() != 1 || vecs[0].size() < 2) {
    return;
  }
  int& first = vecs[0][0];
  erase_second_of_first_then_first_in_callee(vecs);
  std::cout << first << "\n";
}

void erase_second_of_first_then_shrink_in_callee(
    std::vector<std::vector<int>>& vecs) {
  if (vecs.size() == 1) {
    vecs[0].erase(vecs[0].begin() + 1);
    vecs.resize(0);
  }
}

// shrinking the outer vector destroys the inner one
void first_of_first_taken_before_erase_then_shrink_in_callee_bad(
    std::vector<std::vector<int>>& vecs) {
  if (vecs.size() != 1 || vecs[0].size() < 2) {
    return;
  }
  int& first = vecs[0][0];
  erase_second_of_first_then_shrink_in_callee(vecs);
  std::cout << first << "\n";
}

// the lifetime of an inner vector depends on the outer one, so the caller keeps
// invalidating its elements
void FP_range_for_after_erase_second_of_first_in_callee_ok(
    std::vector<std::vector<int>>& vecs) {
  if (vecs.empty()) {
    return;
  }
  erase_second_in_callee(vecs[0]);
  for (int x : vecs[0]) {
    std::cout << x << "\n";
  }
}

struct VectorHolder {
  std::vector<int> vec;
};

void erase_second_of_member_then_holder_in_callee(
    std::vector<VectorHolder>& holders) {
  holders[0].vec.erase(holders[0].vec.begin() + 1);
  holders.erase(holders.begin());
}

// erasing the holder destroys its member vector
void first_of_member_taken_before_erase_in_callee_bad(
    std::vector<VectorHolder>& holders) {
  if (holders.size() != 1 || holders[0].vec.size() < 2) {
    return;
  }
  int& first = holders[0].vec[0];
  erase_second_of_member_then_holder_in_callee(holders);
  std::cout << first << "\n";
}

void range_for_after_erase_second_of_member_in_callee_ok(
    VectorHolder& holder) {
  erase_second_in_callee(holder.vec);
  for (int x : holder.vec) {
    std::cout << x << "\n";
  }
}

void erase_second_then_shrink_and_regrow_in_callee(std::vector<int>& vec) {
  vec.erase(vec.begin() + 1);
  vec.resize(0);
  vec.resize(1);
}

// the vector keeps its capacity, but resize(0) destroyed the first element
void first_taken_before_erase_second_then_shrink_and_regrow_in_callee_bad() {
  std::vector<int> vec;
  vec.reserve(4);
  vec.push_back(1);
  vec.push_back(2);
  int& first = vec[0];
  erase_second_then_shrink_and_regrow_in_callee(vec);
  std::cout << first << "\n";
}

void iterator_at_erased_position_taken_before_callee_erase_bad() {
  std::vector<int> vec = {1, 2, 3};
  auto it = vec.begin() + 1;
  erase_second_in_callee(vec);
  std::cout << *it << "\n";
}

void iterator_after_erased_position_taken_before_callee_erase_bad() {
  std::vector<int> vec = {1, 2, 3};
  auto it = vec.begin() + 2;
  erase_second_in_callee(vec);
  std::cout << *it << "\n";
}

void erase_third_in_callee(std::vector<int>& vec) { vec.erase(vec.begin() + 2); }

void iterator_before_erased_position_taken_before_callee_erase_ok() {
  std::vector<int> vec = {1, 2, 3};
  auto it = vec.begin() + 1;
  erase_third_in_callee(vec);
  std::cout << *it << "\n";
}

std::vector<int>::iterator erase_second_return_next_in_callee(
    std::vector<int>& vec) {
  return vec.erase(vec.begin() + 1);
}

void result_of_callee_erase_with_old_iterator_saved_ok() {
  std::vector<int> vec = {1, 2, 3};
  auto old = vec.begin() + 1;
  auto fresh = erase_second_return_next_in_callee(vec);
  std::cout << *fresh << "\n";
}

std::vector<int>::iterator erase_second_return_second_in_callee(
    std::vector<int>& vec) {
  vec.erase(vec.begin() + 1);
  return vec.begin() + 1;
}

// a fresh iterator at the position of an invalidated one is valid
void fresh_iterator_returned_at_old_position_ok() {
  std::vector<int> vec = {1, 2, 3};
  auto old = vec.begin() + 1;
  auto fresh = erase_second_return_second_in_callee(vec);
  std::cout << *fresh << "\n";
}

void old_iterator_at_returned_position_bad() {
  std::vector<int> vec = {1, 2, 3};
  auto old = vec.begin() + 1;
  auto fresh = erase_second_return_second_in_callee(vec);
  std::cout << *old << "\n";
}

void fresh_iterator_returned_without_old_one_ok() {
  std::vector<int> vec = {1, 2, 3};
  auto fresh = erase_second_return_second_in_callee(vec);
  std::cout << *fresh << "\n";
}

void fresh_iterator_built_at_old_position_ok() {
  std::vector<int> vec = {1, 2, 3};
  auto old = vec.begin() + 1;
  erase_second_in_callee(vec);
  auto fresh = vec.begin() + 1;
  std::cout << *fresh << "\n";
}

void erase_empty_range_in_callee(std::vector<int>& vec) {
  auto pos = vec.begin() + 1;
  vec.erase(pos, pos);
}

// an empty range erases nothing
void iterator_at_empty_range_erased_in_callee_ok() {
  std::vector<int> vec = {1, 2, 3};
  auto it = vec.begin() + 1;
  erase_empty_range_in_callee(vec);
  std::cout << *it << "\n";
}

void iterator_after_empty_range_erased_in_callee_ok() {
  std::vector<int> vec = {1, 2, 3};
  auto it = vec.begin() + 2;
  erase_empty_range_in_callee(vec);
  std::cout << *it << "\n";
}

std::vector<int>::iterator erase_empty_range_return_in_callee(
    std::vector<int>& vec) {
  auto pos = vec.begin() + 1;
  return vec.erase(pos, pos);
}

void result_of_empty_range_erased_in_callee_ok() {
  std::vector<int> vec = {1, 2, 3};
  auto it = erase_empty_range_return_in_callee(vec);
  std::cout << *it << "\n";
}

void erase_second_as_range_in_callee(std::vector<int>& vec) {
  vec.erase(vec.begin() + 1, vec.begin() + 2);
}

void iterator_after_range_erased_in_callee_bad() {
  std::vector<int> vec = {1, 2, 3};
  auto it = vec.begin() + 2;
  erase_second_as_range_in_callee(vec);
  std::cout << *it << "\n";
}

// after the callee shrinks the vector, the second step reaches its end
void advance_to_new_end_after_callee_erase_bad() {
  std::vector<int> vec = {1, 2, 3};
  auto it = vec.begin();
  erase_second_in_callee(vec);
  ++it;
  ++it;
  std::cout << *it << "\n";
}

void advance_within_new_size_after_callee_erase_ok() {
  std::vector<int> vec = {1, 2, 3};
  auto it = vec.begin();
  erase_second_in_callee(vec);
  ++it;
  std::cout << *it << "\n";
}

void loop_over_old_size_after_callee_erase_bad() {
  std::vector<int> vec = {1, 2, 3};
  auto it = vec.begin();
  erase_second_in_callee(vec);
  for (int i = 0; i < 3; ++i, ++it) {
    std::cout << *it << "\n";
  }
}

void loop_over_saved_size_after_callee_erase_bad() {
  std::vector<int> vec = {1, 2, 3};
  auto it = vec.begin();
  auto count = vec.size();
  erase_second_in_callee(vec);
  for (std::size_t i = 0; i < count; ++i, ++it) {
    std::cout << *it << "\n";
  }
}

void loop_over_new_size_after_callee_erase_ok() {
  std::vector<int> vec = {1, 2, 3};
  auto it = vec.begin();
  erase_second_in_callee(vec);
  for (std::size_t i = 0; i < vec.size(); ++i, ++it) {
    std::cout << *it << "\n";
  }
}

// erase invalidates the end() iterators
void loop_to_saved_end_after_callee_erase_bad() {
  std::vector<int> vec = {1, 2, 3};
  auto end = vec.end();
  erase_second_in_callee(vec);
  for (auto it = vec.begin(); it != end; ++it) {
    std::cout << *it << "\n";
  }
}

void loop_to_saved_last_position_after_callee_erase_bad() {
  std::vector<int> vec = {1, 2, 3};
  auto end = vec.begin() + 3;
  erase_second_in_callee(vec);
  for (auto it = vec.begin(); it != end; ++it) {
    std::cout << *it << "\n";
  }
}

void loop_to_end_saved_after_callee_erase_ok() {
  std::vector<int> vec = {1, 2, 3};
  erase_second_in_callee(vec);
  auto end = vec.end();
  for (auto it = vec.begin(); it != end; ++it) {
    std::cout << *it << "\n";
  }
}

void deref_new_end_after_callee_erase_bad() {
  std::vector<int> vec = {1, 2, 3};
  auto it = vec.begin();
  erase_second_in_callee(vec);
  std::cout << *(it + 2) << "\n";
}

void deref_last_after_callee_erase_ok() {
  std::vector<int> vec = {1, 2, 3};
  auto it = vec.begin();
  erase_second_in_callee(vec);
  std::cout << *(it + 1) << "\n";
}

// only the end position is known to be past the end
void FN_deref_past_new_end_after_callee_erase_bad() {
  std::vector<int> vec = {1, 2, 3};
  auto it = vec.begin();
  erase_second_in_callee(vec);
  std::cout << *(it + 3) << "\n";
}

void erase_at_in_callee(std::vector<int>& vec, std::vector<int>::iterator pos) {
  vec.erase(pos);
}

void iterator_before_position_erased_in_callee_ok() {
  std::vector<int> vec = {1, 2, 3, 4};
  auto it = vec.begin() + 1;
  auto erased = vec.begin() + 2;
  erase_at_in_callee(vec, erased);
  std::cout << *it << "\n";
}

void iterator_after_position_erased_in_callee_bad() {
  std::vector<int> vec = {1, 2, 3, 4};
  auto it = vec.begin() + 2;
  auto erased = vec.begin() + 1;
  erase_at_in_callee(vec, erased);
  std::cout << *it << "\n";
}

void new_iterator_after_position_erased_in_callee_ok() {
  std::vector<int> vec = {1, 2, 3, 4};
  auto erased = vec.begin() + 1;
  erase_at_in_callee(vec, erased);
  std::cout << *(vec.begin() + 1) << "\n";
}

void erase_fourth_then_second_in_callee(std::vector<int>& vec) {
  vec.erase(vec.begin() + 3);
  vec.erase(vec.begin() + 1);
}

void first_after_two_erases_in_callee_ok() {
  std::vector<int> vec = {1, 2, 3, 4, 5};
  auto it = vec.begin();
  erase_fourth_then_second_in_callee(vec);
  std::cout << *it << "\n";
}

void read_iterator_between_two_erases_in_callee_bad() {
  std::vector<int> vec = {1, 2, 3, 4, 5};
  auto it = vec.begin() + 2;
  std::cout << *it << "\n";
  erase_fourth_then_second_in_callee(vec);
  std::cout << *it << "\n";
}

// only the position of the first erase on the caller's storage is compared
void FN_iterator_between_two_erases_in_callee_bad() {
  std::vector<int> vec = {1, 2, 3, 4, 5};
  auto it = vec.begin() + 2;
  erase_fourth_then_second_in_callee(vec);
  std::cout << *it << "\n";
}

void double_size_in_callee(std::vector<int>& vec) {
  vec.resize(vec.size() * 2);
}

void deref_vector_element_after_resize_in_callee_bad(std::vector<int>& vec) {
  int* elt = &vec[1];
  double_size_in_callee(vec);
  std::cout << *elt << "\n";
}

void reserve_then_resize_in_callee_ok(std::vector<int>& vec) {
  vec.reserve(vec.size() * 2);
  int* elt = &vec[1];
  double_size_in_callee(vec);
  std::cout << *elt << "\n";
}

struct Point {
  int x;
  int y;
};

void push_back_point_in_callee(std::vector<Point>& points) {
  points.push_back(Point{0, 0});
}

// only the elements are invalidated, not their fields
void FN_element_field_ptr_after_grow_bad(std::vector<Point>& points) {
  int* x = &points[0].x;
  push_back_point_in_callee(points);
  std::cout << *x << "\n";
}

void move_and_push_back_in_callee(std::vector<int>&& vec) {
  std::vector<int> moved{std::move(vec)};
  moved.push_back(42);
}

// The callee destroys the moved storage, including the caller's elements.
void deref_vector_element_after_move_and_push_back_in_callee_bad(
    std::vector<int>& vec) {
  int* elt = &vec[1];
  move_and_push_back_in_callee(std::move(vec));
  std::cout << *elt << "\n";
}

// the capture by value does not call the copy constructor, so the lambda's copy
// shares the elements of vec
void FP_deref_vector_element_after_push_back_on_captured_copy_ok(
    std::vector<int>& vec) {
  int* elt = &vec[1];
  auto f = [vec]() mutable { vec.push_back(42); };
  f();
  std::cout << *elt << "\n";
}

struct VectorRegistry {
  std::vector<int> items;

  int& create(int x) {
    items.push_back(x);
    return items[items.size() - 1];
  }

  int create_twice_bad() {
    int& a = create(1);
    int& b = create(2);
    return a + b;
  }

  int create_once_ok() {
    int& a = create(1);
    return a;
  }
};

void push_back_new_ptr_ok(std::vector<int*>& vec) { vec.push_back(new int(0)); }

int push_back_null_then_back_deref_bad() {
  std::vector<int*> vec;
  vec.push_back(nullptr);
  return *vec.back();
}

int emplace_back_null_then_back_deref_bad() {
  std::vector<int*> vec;
  int* p = nullptr;
  vec.emplace_back(p);
  return *vec.back();
}

struct PtrWrapper {
  int* p;
  PtrWrapper(int* q) : p(q) {}
};

// the element is constructed by the constructor of its class, which
// emplace_back now dispatches
void emplace_back_new_ptr_into_object_ok(std::vector<PtrWrapper>& vec) {
  int* p = new int(0);
  vec.emplace_back(p);
}
