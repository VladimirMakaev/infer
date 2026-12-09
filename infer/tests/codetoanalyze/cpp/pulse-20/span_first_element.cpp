/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <array>
#include <span>
#include <vector>

// The first element of a span, of a zero-offset subspan and of data() is one
// object, whichever is reached first.
namespace span_first_element {

struct Item {
  int tag;
  int* ptr;
};

int subspan_then_index_write_bad() {
  int target = 7;
  std::vector<int*> values(2, &target);
  std::span<int*> s(values);
  auto sub = s.subspan(0);
  *sub.data() = &target;
  s[0] = nullptr;
  return **sub.data();
}

int subspan_then_index_write_ok() {
  int target = 7;
  std::vector<int*> values(2, nullptr);
  std::span<int*> s(values);
  auto sub = s.subspan(0);
  *sub.data() = nullptr;
  s[0] = &target;
  return **sub.data();
}

int subspan_address_array_ok(int& fallback) {
  Item items[2]{{1, &fallback}, {2, &fallback}};
  std::span<Item> s(items);
  auto sub = s.subspan(0);
  if (&s[0] != sub.data()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int subspan_address_vector_ok() {
  std::vector<Item> items(2);
  std::span<Item> s(items);
  auto sub = s.subspan(0);
  if (&s[0] != sub.data()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int subspan_address_std_array_ok(int& fallback) {
  std::array<Item, 2> items{{{1, &fallback}, {2, &fallback}}};
  std::span<Item> s(items);
  auto sub = s.subspan(0);
  if (&s[0] != sub.data()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int index_then_subspan_address_ok(int& fallback) {
  Item items[2]{{1, &fallback}, {2, &fallback}};
  std::span<Item> s(items);
  Item* first = &s[0];
  auto sub = s.subspan(0);
  if (first != sub.data()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// The same through a call.
static int** subspan_data(std::span<int*> s) { return s.subspan(0).data(); }

int callee_subspan_then_index_write_bad() {
  int target = 7;
  std::vector<int*> values(2, &target);
  std::span<int*> s(values);
  int** first = subspan_data(s);
  *first = &target;
  s[0] = nullptr;
  return **first;
}

int callee_subspan_then_index_write_ok() {
  int target = 7;
  std::vector<int*> values(2, &target);
  std::span<int*> s(values);
  int** first = subspan_data(s);
  *first = nullptr;
  s[0] = &target;
  return **first;
}

int index_then_callee_subspan_write_bad() {
  int target = 7;
  std::vector<int*> values(2, &target);
  std::span<int*> s(values);
  int** slot = &s[0];
  int** first = subspan_data(s);
  *first = &target;
  *slot = nullptr;
  return **first;
}

int index_then_callee_subspan_write_ok() {
  int target = 7;
  std::vector<int*> values(2, &target);
  std::span<int*> s(values);
  int** slot = &s[0];
  int** first = subspan_data(s);
  *first = nullptr;
  *slot = &target;
  return **first;
}

} // namespace span_first_element
