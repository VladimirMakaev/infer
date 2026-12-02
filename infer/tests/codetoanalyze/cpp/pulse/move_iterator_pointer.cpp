/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <iterator>
#include <new>
#include <utility>
#include <vector>

namespace move_iterator_pointer {
struct Value {
  int value;
  explicit Value(int value) : value(value) {}
};

template <class T> void relocate(T* output, T* first, T* last) {
  auto begin = std::make_move_iterator(first);
  auto end = std::make_move_iterator(last);
  for (; begin != end; ++begin, ++output) new (output) T(std::move(*begin));
}

void empty_null_range_ok() {
  Value* first = nullptr;
  relocate(first, first, first);
}

void null_value_without_dereference_ok() {
  auto iterator = std::make_move_iterator(static_cast<int*>(nullptr));
  (void)iterator.base();
}

void direct_null_constructor_ok() {
  std::move_iterator<int*> iterator(nullptr);
  (void)iterator.base();
}

void past_end_value_without_dereference_ok() {
  int values[1] = {1};
  auto iterator = std::make_move_iterator(values + 1);
  (void)iterator.base();
}

int pointer_value_ok() {
  int value = 42;
  auto iterator = std::make_move_iterator(&value);
  if (*iterator != 42) {
    int* impossible = nullptr;
    return *impossible;
  }
  return *iterator;
}

int struct_pointer_value_ok() {
  Value value(13);
  auto iterator = std::make_move_iterator(&value);
  if ((*iterator).value != 13) {
    int* impossible = nullptr;
    return *impossible;
  }
  return (*iterator).value;
}

int copied_pointer_value_ok() {
  int value = 42;
  auto iterator = std::make_move_iterator(&value);
  auto copy = iterator;
  if (*copy != 42) {
    int* impossible = nullptr;
    return *impossible;
  }
  return *copy;
}

int converted_pointer_value_ok() {
  int value = 7;
  auto iterator = std::make_move_iterator(&value);
  std::move_iterator<const int*> copy(iterator);
  if (*copy != 7) {
    int* impossible = nullptr;
    return *impossible;
  }
  return *copy;
}

int pointer_to_adaptor_value_ok() {
  int value = 11;
  auto inner = std::make_move_iterator(&value);
  std::move_iterator<decltype(inner)*> outer(&inner);
  if (outer.base() != &inner) {
    int* impossible = nullptr;
    return *impossible;
  }
  return **outer;
}

void dangling_value_without_dereference_ok() {
  int* value = new int(42);
  delete value;
  auto iterator = std::make_move_iterator(value);
  (void)iterator.base();
}

int initialize_through_reference_ok() {
  int value;
  auto iterator = std::make_move_iterator(&value);
  auto&& reference = *iterator;
  reference = 7;
  return value;
}

int value_iterator_value_ok() {
  std::vector<int> values{3};
  auto iterator = std::make_move_iterator(values.begin());
  return *iterator;
}

int null_dereference_bad() {
  auto iterator = std::make_move_iterator(static_cast<int*>(nullptr));
  return *iterator;
}

int copied_null_dereference_bad() {
  auto iterator = std::make_move_iterator(static_cast<int*>(nullptr));
  auto copy = iterator;
  return *copy;
}

int deleted_dereference_bad() {
  int* value = new int(42);
  auto iterator = std::make_move_iterator(value);
  delete value;
  return *iterator;
}

int copied_deleted_dereference_bad() {
  int* value = new int(42);
  auto iterator = std::make_move_iterator(value);
  delete value;
  auto copy = iterator;
  return *copy;
}

int FN_uninitialized_read_bad() {
  int value;
  auto iterator = std::make_move_iterator(&value);
  return *iterator;
}

void uninitialized_pointer_argument_bad() {
  int* pointer;
  (void)std::make_move_iterator(pointer);
}

int value_iterator_null_control_bad() {
  std::vector<int> values{1};
  auto iterator = std::make_move_iterator(values.begin());
  (void)iterator;
  int* pointer = nullptr;
  return *pointer;
}

int manifest_null_control_bad() {
  int* pointer = nullptr;
  return *pointer;
}
} // namespace move_iterator_pointer
