/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <cstddef>
#include <initializer_list>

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

// the elements read through begin() are the ones the caller built
struct Slot {
  int* value;
  explicit Slot(int* v) : value(v) {}
};

int read_if_first_holds(std::initializer_list<Slot> slots, int* q) {
  if (slots.begin()->value != nullptr) {
    return *q;
  }
  return 0;
}

int first_element_field_ok() {
  int x = 0;
  return read_if_first_holds({Slot(nullptr), Slot(&x)}, nullptr);
}

int first_element_field_bad() {
  int x = 0;
  return read_if_first_holds({Slot(&x), Slot(nullptr)}, nullptr);
}

int deref_first(std::initializer_list<int*> pointers) {
  return **pointers.begin();
}

int first_element_contents_ok() {
  int x = 0;
  return deref_first({&x});
}

int first_element_contents_bad() {
  int* p = nullptr;
  return deref_first({p});
}

int iterate_local_list_ok() {
  int* q = nullptr;
  for (const Slot& slot : {Slot(nullptr), Slot(nullptr)}) {
    if (slot.value != nullptr) {
      return *q;
    }
  }
  return 0;
}

int iterate_local_list_bad() {
  int x = 0;
  int* q = nullptr;
  for (const Slot& slot : {Slot(nullptr), Slot(&x)}) {
    if (slot.value != nullptr) {
      return *q;
    }
  }
  return 0;
}

std::size_t rows(std::initializer_list<std::initializer_list<int>> matrix) {
  return matrix.size();
}

// the first row is a list too, and its own size is not the outer list's
int size_of_nested_list_ok() {
  if (rows({{1, 2, 3}, {4}}) != 2) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int read_if_second_holds(std::initializer_list<Slot> slots, int* q) {
  if ((slots.begin() + 1)->value != nullptr) {
    return *q;
  }
  return 0;
}

// a read at a computed address does not stay in the callee's summary, so the
// condition on the element the caller built is lost
int FP_second_element_field_ok() {
  int x = 0;
  return read_if_second_holds({Slot(&x), Slot(nullptr)}, nullptr);
}

int read_if_both_views_hold(std::initializer_list<Slot> slots, int* q) {
  const Slot* first = slots.begin();
  if (first->value != nullptr && first[0].value != nullptr) {
    return *q;
  }
  return 0;
}

int both_views_ok() {
  return read_if_both_views_hold({Slot(nullptr)}, nullptr);
}

int both_views_bad() {
  int x = 0;
  return read_if_both_views_hold({Slot(&x)}, nullptr);
}

// a mutable member can be written through the const element, so begin() reads
// it as an unknown value rather than as built
struct MutableSlot {
  mutable int* value;
  explicit MutableSlot(int* v) : value(v) {}
};

int write_indexed_then_guard_bad() {
  int x = 0;
  std::initializer_list<MutableSlot> slots = {MutableSlot(&x)};
  slots.begin()[0].value = nullptr;
  if (slots.begin()->value == nullptr) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int write_through_field_address_then_guard_bad() {
  int x = 0;
  std::initializer_list<MutableSlot> slots = {MutableSlot(&x)};
  int** field = &slots.begin()[0].value;
  *field = nullptr;
  if (slots.begin()->value == nullptr) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

int write_indexed_then_read_ok() {
  int x = 0;
  std::initializer_list<MutableSlot> slots = {MutableSlot(nullptr)};
  slots.begin()[0].value = &x;
  return *slots.begin()->value;
}

// elements 1 to 3 are linked to begin() + k, later ones only to begin()[k]
int linked_offset_bad() {
  int x = 0;
  std::initializer_list<Slot> slots = {
      Slot(&x), Slot(&x), Slot(&x), Slot(nullptr), Slot(&x)};
  return *(slots.begin() + 3)->value;
}

int FN_offset_past_links_bad() {
  int x = 0;
  std::initializer_list<Slot> slots = {
      Slot(&x), Slot(&x), Slot(&x), Slot(&x), Slot(nullptr)};
  return *(slots.begin() + 4)->value;
}

// element 0 is not copied when its fields would not fit next to the elements
struct Wide {
  int* value;
  int a0 = 0, a1 = 0, a2 = 0, a3 = 0, a4 = 0, a5 = 0, a6 = 0, a7 = 0, a8 = 0,
      a9 = 0, a10 = 0, a11 = 0, a12 = 0, a13 = 0, a14 = 0, a15 = 0, a16 = 0,
      a17 = 0, a18 = 0, a19 = 0, a20 = 0, a21 = 0, a22 = 0, a23 = 0, a24 = 0,
      a25 = 0, a26 = 0, a27 = 0, a28 = 0, a29 = 0, a30 = 0, a31 = 0, a32 = 0,
      a33 = 0;
  explicit Wide(int* v) : value(v) {}
};

int wide_last_element_bad() {
  int x = 0;
  std::initializer_list<Wide> rows = {
      Wide(&x), Wide(&x), Wide(&x), Wide(&x), Wide(&x), Wide(&x),
      Wide(&x), Wide(&x), Wide(&x), Wide(&x), Wide(&x), Wide(&x),
      Wide(&x), Wide(&x), Wide(&x), Wide(&x), Wide(&x), Wide(&x),
      Wide(&x), Wide(&x), Wide(&x), Wide(&x), Wide(&x), Wide(&x),
      Wide(&x), Wide(&x), Wide(&x), Wide(&x), Wide(&x), Wide(nullptr)};
  return *rows.begin()[29].value;
}

int wide_list_size_ok() {
  int x = 0;
  std::initializer_list<Wide> rows = {
      Wide(&x), Wide(&x), Wide(&x), Wide(&x), Wide(&x), Wide(&x),
      Wide(&x), Wide(&x), Wide(&x), Wide(&x), Wide(&x), Wide(&x),
      Wide(&x), Wide(&x), Wide(&x), Wide(&x), Wide(&x), Wide(&x),
      Wide(&x), Wide(&x), Wide(&x), Wide(&x), Wide(&x), Wide(&x),
      Wide(&x), Wide(&x), Wide(&x), Wide(&x), Wide(&x), Wide(&x)};
  if (rows.size() != 30) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

// the first row and the outer list share an address, so the row reads the
// outer list's begin and size
int FP_nested_first_row_begin_ok() {
  std::initializer_list<std::initializer_list<int>> rows = {{1, 2, 3}, {4}};
  if (*rows.begin()->begin() != 1) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

} // namespace initializer_list
