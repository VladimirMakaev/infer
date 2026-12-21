/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <deque>
#include <memory>
#include <vector>

// Destroying a container invalidates its storage. The index of an element is
// not part of that storage: all the zeros of a path are one value, which is
// also every null pointer of the path, so invalidating the index of element 0
// made later null dereferences read as uses of the destroyed container.
namespace destroyed_storage_index {

std::vector<int> unknown_vector();
std::deque<int> unknown_deque();
int* unknown_pointer();

int null_after_vector_temporary_bad() {
  int x = unknown_vector().front();
  int* p = nullptr;
  return *p + x;
}

int null_after_deque_temporary_bad() {
  int x = unknown_deque().front();
  int* p = nullptr;
  return *p + x;
}

int null_checked_after_vector_temporary_bad() {
  int x = unknown_vector().front();
  int* p = unknown_pointer();
  if (p == nullptr) {
    return *p + x;
  }
  return 0;
}

int* null_returned_after_vector_temporary(int* out) {
  *out = unknown_vector().front();
  return nullptr;
}

int null_from_callee_after_vector_temporary_bad() {
  int x = 1;
  return *null_returned_after_vector_temporary(&x);
}

int non_null_after_vector_temporary_ok() {
  int y = 1;
  int x = unknown_vector().front();
  int* p = &y;
  return *p + x;
}

// A pointer found equal to a null sentinel, a null field or a null returned by
// a callee is that null on the branch, so its dereference is a null
// dereference.
int equal_to_null_sentinel_bad() {
  int x = unknown_vector().front();
  int* sentinel = nullptr;
  int* p = unknown_pointer();
  if (p == sentinel) {
    return *p + x;
  }
  return x;
}

struct Config {
  int* sentinel;
};

int equal_to_null_field_bad() {
  int x = unknown_vector().front();
  Config config{nullptr};
  int* p = unknown_pointer();
  if (p == config.sentinel) {
    return *p + x;
  }
  return x;
}

int* null_sentinel() { return nullptr; }

int equal_to_null_from_callee_bad() {
  int* p = unknown_pointer();
  if (p == null_sentinel()) {
    return *p;
  }
  return 0;
}

int not_equal_to_null_sentinel_ok() {
  int* sentinel = nullptr;
  int* p = unknown_pointer();
  if (p != sentinel) {
    return *p;
  }
  return 0;
}

// A null pointer is reported only when a null constant or a comparison to null
// is on the path of the access. This zero has neither: it was reported only as
// a use of the destroyed vector, and is not reported when no vector is
// destroyed before it either.
int FN_empty_size_as_pointer_after_vector_bad() {
  int x;
  {
    std::vector<int> v;
    v.push_back(7);
    x = v.front();
  }
  auto n = std::vector<int>().size();
  return *reinterpret_cast<int*>(n) + x;
}

// the element itself is storage and stays invalid
int element_after_vector_destroyed_bad() {
  int* q;
  {
    std::vector<int> v = unknown_vector();
    q = &v.front();
  }
  return *q;
}

int element_after_deque_destroyed_bad() {
  int* q;
  {
    std::deque<int> d = unknown_deque();
    q = &d.front();
  }
  return *q;
}

// Iterating a vector indexes element 0 with the zero, and a copy of the vector
// indexes its own element 0 with the same zero. Destroying a by-value copy made
// the next iterator of the original read as invalid.
template <typename C, typename F>
F for_each_by_value(C c, F f) {
  return std::for_each<typename C::iterator, F>(c.begin(), c.end(), f);
}

size_t iterate_after_by_value_copy_ok() {
  std::vector<int> v = unknown_vector();
  for (auto& x : v) {
    x++;
  }
  for_each_by_value(v, [](int& x) { x--; });
  int n = 0;
  for (auto& x : v) {
    n += x;
  }
  return v.size() + n;
}

struct Node {
  int id;
};

std::vector<std::shared_ptr<Node>> unknown_nodes();
bool node_less(const std::shared_ptr<Node>& a, const std::shared_ptr<Node>& b);

std::vector<std::shared_ptr<Node>> sort_after_by_value_copy_ok() {
  std::vector<std::shared_ptr<Node>> nodes = unknown_nodes();
  for (auto& node : nodes) {
    node->id = 0;
  }
  for_each_by_value(nodes, [](std::shared_ptr<Node>& node) { node->id++; });
  for (auto& node : nodes) {
    node->id--;
  }
  std::sort(nodes.begin(), nodes.end(), node_less);
  return nodes;
}

// an element of the destroyed copy is still invalid
template <typename C>
int* first_of_by_value(C c) {
  c.front()++;
  return &c.front();
}

int element_of_by_value_copy_bad() {
  std::vector<int> v = unknown_vector();
  for (auto& x : v) {
    x++;
  }
  int* p = first_of_by_value(v);
  return *p;
}

void observe(int x);
void observe_pointer(int* p);

void overwrite_by_value(std::vector<int> c) {
  for (int& x : c) {
    x = 0;
    observe(x);
  }
}

// the callee overwrites its copy and the original is read afterwards, so the
// copy is needed: a move would change what the second loop reads
void snapshot_then_iterate_ok() {
  std::vector<int> v = unknown_vector();
  for (int& x : v) {
    x++;
  }
  overwrite_by_value(v);
  for (int x : v) {
    observe(x);
  }
}

void snapshot_by_algorithm_then_iterate_ok() {
  std::vector<int> v = unknown_vector();
  for (int& x : v) {
    x++;
  }
  for_each_by_value(v, [](int& x) { observe_pointer(&x); });
  for (int x : v) {
    observe(x);
  }
}

// the source is not used after the copy, so the copy is still unnecessary
void copy_to_by_value_last_use_bad() {
  std::vector<int> v = unknown_vector();
  for (auto& x : v) {
    x++;
  }
  for_each_by_value(v, [](int& x) { x--; });
}

} // namespace destroyed_storage_index
