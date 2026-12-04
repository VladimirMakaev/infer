/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The heap select of the standard libraries: sorts [first, middle) with the
// smallest elements of [first, last). Its loop over [middle, last) is empty
// when middle == last, as when std::sort heap sorts.
namespace std {
template <class Compare, class RandomAccessIterator>
RandomAccessIterator __partial_sort(RandomAccessIterator first,
                                    RandomAccessIterator middle,
                                    RandomAccessIterator last,
                                    Compare& comp) {
  if (first == middle) {
    return last;
  }
  RandomAccessIterator i = middle;
  for (; i != last; ++i) {
    if (comp(*i, *first)) {
      int tmp = *i;
      *i = *first;
      *first = tmp;
    }
  }
  return i;
}
} // namespace std

struct Less {
  bool operator()(int a, int b) const { return a < b; }
};

void heap_sort_ok() {
  int a[4] = {4, 3, 2, 1};
  Less less;
  std::__partial_sort(a, a + 4, a + 4, less);
}

void partial_sort_ok() {
  int a[4] = {4, 3, 2, 1};
  Less less;
  std::__partial_sort(a, a + 2, a + 4, less);
}

// Like libc++'s std::sort, which heap sorts in constant evaluation.
void sort(int* first, int* last) {
  Less less;
  if (__builtin_is_constant_evaluated()) {
    std::__partial_sort(first, last, last, less);
  }
}

void call_sort_ok() {
  int a[4] = {4, 3, 2, 1};
  sort(a, a + 4);
}

void heap_sort_past_end_bad() {
  int a[4] = {4, 3, 2, 1};
  Less less;
  std::__partial_sort(a, a + 5, a + 5, less);
}

void call_sort_past_end_bad() {
  int a[4] = {4, 3, 2, 1};
  sort(a, a + 6);
}

// An iterator class passed by value: the body of the heap select is analyzed,
// which does not see that the loop is empty.
struct Iterator {
  int* p;
  int& operator*() const { return *p; }
  Iterator& operator++() {
    ++p;
    return *this;
  }
  bool operator==(const Iterator& other) const { return p == other.p; }
  bool operator!=(const Iterator& other) const { return p != other.p; }
};

void FP_heap_sort_iterator_class_ok() {
  int a[4] = {4, 3, 2, 1};
  Less less;
  Iterator first{a}, last{a + 4};
  std::__partial_sort(first, last, last, less);
}
