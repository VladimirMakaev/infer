/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <cstddef>
#include <memory>
#include <vector>

// A check on a vector (nonempty, or every element of some kind) followed by a
// getter on the same vector, in the shape of toml++'s array:
// is_array_of_tables() and !empty(), then get_as<table>(0).
namespace guarded_getter {

const int kTable = 1;

struct Node {
  int kind;
  int value;
  // this for a table, nullptr otherwise
  Node* as_table() { return kind == kTable ? this : nullptr; }
};

class Array {
  std::vector<std::unique_ptr<Node>> elems_;

 public:
  bool empty() const { return elems_.empty(); }

  // false for an empty array, like toml++'s is_homogeneous
  bool is_homogeneous(int kind) const {
    if (elems_.empty()) {
      return false;
    }
    for (const auto& elem : elems_) {
      if (elem->kind != kind) {
        return false;
      }
    }
    return true;
  }

  // true for an empty array
  bool all_of_kind(int kind) const {
    for (const auto& elem : elems_) {
      if (elem->kind != kind) {
        return false;
      }
    }
    return true;
  }

  Node* get(size_t index) {
    return index < elems_.size() ? elems_[index].get() : nullptr;
  }

  Node* get_table(size_t index) {
    if (Node* node = get(index)) {
      return node->as_table();
    }
    return nullptr;
  }
};

// no body: like toml++'s virtual node::as_array()
Array* unknown_array();

// the traversal dereferenced every element, the first one included, and
// checked its kind
int homogeneous_then_first_ok() {
  Array* arr = unknown_array();
  if (!arr || !arr->is_homogeneous(kTable)) {
    return 0;
  }
  return arr->get_table(0)->value;
}

int homogeneous_nonempty_then_first_ok() {
  Array* arr = unknown_array();
  if (!arr || !arr->is_homogeneous(kTable)) {
    return 0;
  }
  if (arr->empty()) {
    return 0;
  }
  return arr->get_table(0)->value;
}

// a nonempty array is traversed at least once
int all_of_kind_nonempty_then_first_ok() {
  Array* arr = unknown_array();
  if (!arr || !arr->all_of_kind(kTable) || arr->empty()) {
    return 0;
  }
  return arr->get_table(0)->value;
}

int unguarded_first_bad() {
  Array* arr = unknown_array();
  if (!arr) {
    return 0;
  }
  return arr->get_table(0)->value;
}

// nonempty, but the first element may be null or not a table
int nonempty_then_first_bad() {
  Array* arr = unknown_array();
  if (!arr || arr->empty()) {
    return 0;
  }
  return arr->get_table(0)->value;
}

// the check is on another array
int homogeneous_other_array_bad() {
  Array* checked = unknown_array();
  Array* read = unknown_array();
  if (!checked || !read || !checked->is_homogeneous(kTable)) {
    return 0;
  }
  return read->get_table(0)->value;
}

// an array of one element has no second one
int homogeneous_then_second_bad() {
  Array* arr = unknown_array();
  if (!arr || !arr->is_homogeneous(kTable)) {
    return 0;
  }
  return arr->get_table(1)->value;
}

// the check holds on an empty array
int all_of_kind_then_first_bad() {
  Array* arr = unknown_array();
  if (!arr || !arr->all_of_kind(kTable)) {
    return 0;
  }
  return arr->get_table(0)->value;
}

// The modelled size of a vector the procedure changed does not decide a
// comparison of its iterators: the models update size and storage separately.
int empty_after_copy_assignment_bad() {
  std::vector<int> v;
  v.push_back(1);
  std::vector<int> seed;
  const std::vector<int> empty(seed);
  v = empty;
  if (v.cbegin() == v.cend()) {
    return *static_cast<int*>(nullptr);
  }
  return 0;
}

// the first comparison must not decide the one after the append
int compare_after_reserved_append_bad() {
  std::vector<int> v;
  v.reserve(1);
  if (v.cbegin() != v.cend()) {
    return 0;
  }
  v.push_back(1);
  bool empty = v.cbegin() == v.cend();
  return *static_cast<int*>(nullptr) + empty;
}

// resize(1, &live) fills the element that push_back(nullptr) once held
int dereference_after_refill_ok(std::size_t capacity) {
  int live = 1;
  std::vector<int*> v;
  v.reserve(capacity);
  v.push_back(nullptr);
  v.resize(0);
  v.resize(1, &live);
  return **v.begin();
}

} // namespace guarded_getter
