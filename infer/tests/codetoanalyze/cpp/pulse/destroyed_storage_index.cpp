/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <deque>
#include <vector>

// Destroying a container invalidates its storage. The index of an element is not part of that
// storage: all the zeros of a path are one value, which is also every null pointer of the path,
// so invalidating the index of element 0 made later null dereferences read as uses of the
// destroyed container.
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

// A null pointer is reported only when a null constant or a comparison to null is on the path of
// the access. This zero has neither: it was reported only as a use of the destroyed vector, and
// is not reported when no vector is destroyed before it either.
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

} // namespace destroyed_storage_index
