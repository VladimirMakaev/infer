/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// libc++'s std::type_index, whose headers are outside the project: its
// constructors get no body here, as in type_index_model.cpp, and are recognized
// through libc++'s own layout.
#include <typeindex>
#include <typeinfo>
#include <utility>

namespace type_index_libcxx {

int null_dereference_after_construction_bad() {
  std::type_index index(typeid(int));
  int* p = nullptr;
  return *p;
}

bool new_index_leaked_bad() {
  std::type_index* index = new std::type_index(typeid(int));
  return index != nullptr;
}

bool copied_index_leaked_bad(const std::type_index& other) {
  std::type_index* index = new std::type_index(other);
  return index != nullptr;
}

bool moved_index_leaked_bad() {
  std::type_index local(typeid(int));
  std::type_index* index = new std::type_index(std::move(local));
  return index != nullptr;
}

bool new_index_deleted_ok() {
  std::type_index* index = new std::type_index(typeid(int));
  bool allocated = index != nullptr;
  delete index;
  return allocated;
}

} // namespace type_index_libcxx
