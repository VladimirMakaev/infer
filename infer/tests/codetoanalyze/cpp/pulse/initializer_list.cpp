/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <cstddef>
#include <cstdint>
#include <initializer_list>
#include <memory>
#include <vector>

namespace initializer_list {

// a buffer whose storage is null when it is empty
struct IntBuffer {
  int* begin_ = nullptr;
  int* end_ = nullptr;

  IntBuffer(std::initializer_list<int> list) {
    std::size_t n = list.size();
    begin_ = n ? new int[n] : nullptr;
    end_ = begin_;
    for (const int* p = list.begin(); p != list.end(); ++p) {
      *end_++ = *p;
    }
  }

  ~IntBuffer() { delete[] begin_; }
};

int read_first_of_list_ok() {
  IntBuffer buffer{1, 2, 3};
  return *buffer.begin_;
}

std::size_t size_of(std::initializer_list<int> list) { return list.size(); }

int size_of_list_bad() {
  if (size_of({1, 2, 3}) == 3) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int size_of_list_ok() {
  if (size_of({1, 2, 3}) != 3) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int sum(std::initializer_list<int> list) {
  int s = 0;
  for (int x : list) {
    s += x;
  }
  return s;
}

int sum_of_list_ok() { return sum({1, 2}); }

int begin_end_of_local_list_ok() {
  std::initializer_list<int> list = {1, 2, 3};
  if (list.end() - list.begin() != static_cast<long>(list.size())) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// a materialized list retains the length of its backing array
int size_of_local_list_ok() {
  std::initializer_list<int> list = {1, 2, 3};
  if (list.size() != 3) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

struct Res {
  int v;
};

const Res* id_or_null(const Res* p) {
  if (!p) {
    return nullptr;
  }
  return p;
}

// the elements are read through the list's pointers, not through subscripts
int first_element_through_begin_ok() {
  Res a{1}, b{2};
  std::initializer_list<const Res*> list = {&a, &b};
  return id_or_null(*list.begin())->v;
}

int loop_over_elements_ok() {
  Res a{1}, b{2}, c{3};
  int n = 0;
  for (const Res* p : {&a, &b, &c}) {
    n += id_or_null(p)->v;
  }
  return n;
}

const Res* second_of(std::initializer_list<const Res*> list) { return *(list.begin() + 1); }

// the precondition of a callee does not record the type it reads through the begin pointer of a
// list parameter, so the caller's elements do not reach it
int FP_second_element_in_callee_ok() {
  Res a{1}, b{2};
  return id_or_null(second_of({&a, &b}))->v;
}

int first_element_null_bad() {
  Res a{1};
  std::initializer_list<const Res*> list = {nullptr, &a};
  return (*list.begin())->v;
}

int loop_first_element_null_bad() {
  Res a{1};
  int n = 0;
  for (const Res* p : {static_cast<const Res*>(nullptr), static_cast<const Res*>(&a)}) {
    n += p->v;
  }
  return n;
}

int loop_second_element_null_bad() {
  Res a{1};
  int n = 0;
  for (const Res* p : {static_cast<const Res*>(&a), static_cast<const Res*>(nullptr)}) {
    n += p->v;
  }
  return n;
}

std::shared_ptr<const Res> make_res() { return std::make_shared<const Res>(Res{1}); }

std::shared_ptr<const Res> make_null_res() { return nullptr; }

const Res* get_or_null(const std::shared_ptr<const Res>& res) {
  if (!res) {
    return nullptr;
  }
  return res.get();
}

int loop_over_shared_ptrs_ok() {
  int n = 0;
  for (const auto& res : {make_res(), make_res()}) {
    n += get_or_null(res)->v;
  }
  return n;
}

int loop_over_shared_ptrs_null_factory_bad() {
  int n = 0;
  for (const auto& res : {make_res(), make_null_res()}) {
    n += get_or_null(res)->v;
  }
  return n;
}

// copying a vector made from a list copies its elements without dereferencing them
std::size_t copy_vector_of_null_element_ok() {
  std::vector<const Res*> elements = {nullptr};
  std::vector<const Res*> copy{elements};
  copy.push_back(nullptr);
  return copy.size() + elements.size();
}

// writing to a vector made from a list leaves the list's elements alone
int vector_of_list_changed_ok() {
  int i = 1;
  std::initializer_list<int*> list = {&i, &i};
  std::vector<int*> v(list);
  v[1] = nullptr;
  return **(list.begin() + 1);
}

// a vector made from a named list receives a copy of the list, and the elements it copies from
// there are unknown: copying them may run their copy constructors
int FN_vector_of_named_list_bad() {
  int i = 1;
  std::initializer_list<int*> list = {&i, nullptr};
  std::vector<int*> v(list);
  return *v[1];
}

struct Tagged {
  int tag;
  Tagged(int t) : tag(t) {}
  Tagged(const Tagged& other) : tag(other.tag + 1) {}
};

int vector_of_named_list_copies_elements_bad() {
  std::initializer_list<Tagged> list = {Tagged(1)};
  std::vector<Tagged> v(list);
  if (v[0].tag == 2) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int FP_vector_of_named_list_copies_elements_ok() {
  std::initializer_list<Tagged> list = {Tagged(1)};
  std::vector<Tagged> v(list);
  if (v[0].tag == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// a list of lists: each inner list has a size of its own
int nested_equal_sizes_bad() {
  std::initializer_list<std::initializer_list<int>> lists = {{1}, {2}};
  if (lists.begin()->size() == (lists.begin() + 1)->size()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int nested_equal_sizes_ok() {
  std::initializer_list<std::initializer_list<int>> lists = {{1}, {2}};
  if (lists.begin()->size() != (lists.begin() + 1)->size()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// a byte view of the elements does not read whole elements
int byte_view_of_elements_bad() {
  std::initializer_list<std::uint64_t> values = {0, 1};
  auto bytes = reinterpret_cast<const unsigned char*>(values.begin());
  if (*(bytes + 1) == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int second_element_bad() {
  std::initializer_list<std::uint64_t> values = {0, 1};
  if (*(values.begin() + 1) == 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int second_element_ok() {
  std::initializer_list<std::uint64_t> values = {0, 1};
  if (*(values.begin() + 1) != 1) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct Pair {
  unsigned char first, second;
};

// stepping a byte view by the size of an element and casting back reaches the second element, but
// offsets do not record the stride they were taken with
int byte_step_cast_back_field_bad() {
  std::initializer_list<Pair> pairs = {{1, 0}, {2, 0}, {3, 0}};
  auto bytes = reinterpret_cast<const unsigned char*>(pairs.begin());
  auto next = reinterpret_cast<const Pair*>(bytes + sizeof(Pair));
  if (next->first == 2) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int byte_step_cast_back_deref_bad() {
  std::initializer_list<int> values = {1, 2, 3};
  auto bytes = reinterpret_cast<const unsigned char*>(values.begin());
  auto next = reinterpret_cast<const int*>(bytes + sizeof(int));
  if (*next == 2) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

struct Counter {
  mutable int hits;
};

// defined in another translation unit, where it may write [hits] through the const reference
void touch(const Counter& counter);

int hits_of(const Counter& counter) { return counter.hits; }

int field_read_after_unknown_call_bad() {
  std::initializer_list<Counter> counters = {{1}, {3}};
  touch(*counters.begin());
  if (counters.begin()->hits == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int callee_read_after_unknown_call_bad() {
  std::initializer_list<Counter> counters = {{1}, {3}};
  touch(*counters.begin());
  if (hits_of(*counters.begin()) == 0) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// 62 elements: the backing array holds nothing but the elements, so making the list drops none of
// them (pulse-recency-limit)
#define TIMES8(x) x, x, x, x, x, x, x, x
#define TIMES61(x) TIMES8(x), TIMES8(x), TIMES8(x), TIMES8(x), TIMES8(x), TIMES8(x), TIMES8(x), \
                   x, x, x, x, x

int subscript_first_of_62_bad() {
  int i = 1;
  std::initializer_list<int*> l = {nullptr, TIMES61(&i)};
  return *l.begin()[0];
}

int subscript_first_of_62_ok() {
  int i = 1;
  std::initializer_list<int*> l = {&i, TIMES61(&i)};
  if (!l.begin()[0]) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int vector_first_of_62_bad() {
  int i = 1;
  std::vector<int*> v = {nullptr, TIMES61(&i)};
  return *v[0];
}

int vector_first_of_62_ok() {
  int i = 1;
  std::vector<int*> v = {&i, TIMES61(&i)};
  if (!v[0]) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// the list's storage dies at the end of the full expression
const int* return_begin_of_temporary_list_bad() {
  return std::initializer_list<int>{1, 2}.begin();
}

} // namespace initializer_list
