/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <vector>

// A callee reads element [i] of a vector, then erases at begin() + i. Its summary holds two
// element values, at [i] and at [0], and the erase invalidates both. Called with i == 0 they
// are one caller value. The path to them goes through an array index, which an alias
// specialization cannot express, but the callee could not have told them apart: only the [i]
// value has a cell, and an operation on the vector invalidated both. The summary must still be
// applied, for its writes. Its invalidations of those elements are not: the model makes them
// whenever it cannot prove an index is before the erased position, so for the caller they are
// only possible. When the callee could have told the values apart, or another pre/post pair of
// the call had to be given up, the call stays unknown, as before.

namespace alias_invalidated_element {

struct Elem {
  int k;
};

struct Owner {
  std::vector<Elem> items;
  int flag;
  void remove_at(int i);
  void remove_at_marking(int i, bool mark);
  void erase_with_flag(int i, int j, bool simple);
  void read_then_erase(int read_index, int erase_index);
  int read_then_grow(int i);
};

void Owner::remove_at(int i) {
  int k = items[i].k;
  flag = 1 + (k - k);
  items.erase(items.begin() + i);
}

// The write is what makes the null dereference unreachable; dropping the summary of
// [remove_at] made it reachable.
void remove_first_keeps_write_ok(Owner* o) {
  if (!o->items.empty()) {
    o->flag = 0;
    o->remove_at(0);
    if (o->flag == 0) {
      int* q = nullptr;
      *q = 1;
    }
  }
}

// the same, at each iteration of the loop that empties the vector
void remove_all_keeps_write_ok(Owner* o) {
  while (!o->items.empty()) {
    o->flag = 0;
    o->remove_at(0);
    if (o->flag == 0) {
      int* q = nullptr;
      *q = 1;
    }
  }
}

// CONTROL: the branch that the write leads to is still analysed
void remove_first_reachable_null_bad() {
  Owner o;
  o.items.push_back(Elem{1});
  o.remove_at(0);
  if (o.flag == 1) {
    int* q = nullptr;
    *q = 1;
  }
}

// The erase does invalidate the caller's reference to the element, but the callee's invalidation
// of an element it could not tell from the others is not transferred.
int FN_remove_first_then_read_stale_element_bad() {
  Owner o;
  o.items.push_back(Elem{1});
  Elem& first = o.items[0];
  o.remove_at(0);
  return first.k;
}

// one write on each side of a test on [mark]; both sides meet the alias
void Owner::remove_at_marking(int i, bool mark) {
  int k = items[i].k;
  if (mark) {
    flag = 1 + (k - k);
  } else {
    flag = 2;
  }
  items.erase(items.begin() + i);
}

// the [!mark] side of the summary is unsatisfiable here and must stay discarded
void remove_first_other_side_ok(Owner* o) {
  if (!o->items.empty()) {
    o->remove_at_marking(0, true);
    if (o->flag == 2) {
      int* q = nullptr;
      *q = 1;
    }
  }
}

// CONTROL: the [mark] side applies
void remove_first_taken_side_bad() {
  Owner o;
  o.items.push_back(Elem{1});
  o.remove_at_marking(0, true);
  if (o.flag == 1) {
    int* q = nullptr;
    *q = 1;
  }
}

// one side writes element [i] and reads element [j], which the callee cannot tell apart
void Owner::erase_with_flag(int i, int j, bool simple) {
  if (simple) {
    int k = items[i].k;
    flag = 1 + (k - k);
  } else {
    items[i].k = 2;
    flag = items[j].k;
  }
  items.erase(items.begin() + i);
}

// The [!simple] side cannot be applied with i == j == 0, and with it the call stays unknown: the
// [simple] side alone would make the call known and drop the side that reaches the dereference.
void given_up_side_can_reach_null_bad(bool simple) {
  Owner o;
  o.items.push_back(Elem{0});
  o.erase_with_flag(0, 0, simple);
  if (o.flag == 2) {
    int* q = nullptr;
    *q = 1;
  }
}

void simple_side_alone_cannot_reach_null_ok() {
  Owner o;
  o.items.push_back(Elem{0});
  o.erase_with_flag(0, 0, true);
  if (o.flag == 2) {
    int* q = nullptr;
    *q = 1;
  }
}

void Owner::read_then_erase(int read_index, int erase_index) {
  int k = items[read_index].k;
  flag = 1 + (k - k);
  items.erase(items.begin() + erase_index);
}

// erasing the second element leaves the first one alone
int first_survives_erase_of_second_ok() {
  Owner o;
  o.items.push_back(Elem{1});
  o.items.push_back(Elem{2});
  Elem& first = o.items[0];
  o.read_then_erase(0, 1);
  return first.k;
}

// CONTROL: the code after the valid read is still analysed
int null_after_surviving_first_element_bad() {
  Owner o;
  o.items.push_back(Elem{1});
  o.items.push_back(Elem{2});
  Elem& first = o.items[0];
  o.read_then_erase(0, 1);
  int k = first.k;
  int* q = nullptr;
  *q = 1;
  return k;
}

// The first element is erased, but as for FN_remove_first_then_read_stale_element_bad the callee's
// invalidation is not transferred.
int FN_first_dies_on_erase_of_first_bad() {
  Owner o;
  o.items.push_back(Elem{1});
  o.items.push_back(Elem{2});
  Elem& first = o.items[0];
  o.read_then_erase(0, 0);
  return first.k;
}

int Owner::read_then_grow(int i) {
  auto* first = &items[0];
  int value = items[i].k;
  items.push_back(Elem{2});
  return value + (first == nullptr ? 1 : 0);
}

// with the capacity reserved, the push_back reallocates nothing
int reserved_element_survives_growth_ok() {
  Owner o;
  o.items.reserve(16);
  o.items.push_back(Elem{1});
  Elem* first = &o.items[0];
  o.read_then_grow(0);
  return first->k;
}

struct Nums {
  std::vector<int> values;
  int flag;
  void write_read_erase(int i, int j);
};

// writes element [i], reads element [j], then erases at begin(): the erase invalidates all three
void Nums::write_read_erase(int i, int j) {
  values[i] = 1;
  flag = values[j];
  values.erase(values.begin());
}

// With i == j == 0 the read sees the write and [flag] is 1. The erase invalidates all three element
// values together, but the [i] and [j] values both have cells, so the summary computed for distinct
// elements cannot be applied: the call is treated as unknown and this stays reachable.
void write_then_read_same_element_bad() {
  Nums n;
  n.values.push_back(0);
  n.write_read_erase(0, 0);
  if (n.flag == 1) {
    int* q = nullptr;
    *q = 1;
  }
}

// the read is of the other element, which the write does not touch: [flag] is 0
void write_then_read_other_element_ok() {
  Nums n;
  n.values.push_back(0);
  n.values.push_back(0);
  n.write_read_erase(0, 1);
  if (n.flag == 1) {
    int* q = nullptr;
    *q = 1;
  }
}

struct Slots {
  int* cells[4];
  int flag;
};

void release_first(Slots* s, int i) {
  int v = *s->cells[i];
  s->flag = 1 + (v - v);
  delete s->cells[0];
}

// FP: here the addresses of the [0] and [i] elements are both dereferenced, so the callee's
// pre has a cell for each and cannot be applied when they are one address. The call is treated
// as unknown and the write is lost.
void FP_release_first_keeps_write_ok(Slots* s) {
  s->flag = 0;
  release_first(s, 0);
  if (s->flag == 0) {
    int* q = nullptr;
    *q = 1;
  }
}

struct Pair {
  int* cells[2];
};

// writes through [dst], reads through cell [j], then deletes what cell [i] points to
int put_read_release(Pair* s, int i, int j, int* dst) {
  int* to_release = s->cells[i];
  *dst = 1;
  int result = *s->cells[j];
  delete to_release;
  return result;
}

// With one pointer in both cells and as [dst], the read sees the write and the call returns 1.
// Three callee values are one caller value and two of them have cells, so the summary computed
// for distinct values cannot be applied: the call is treated as unknown and this stays reachable.
void same_pointer_in_two_cells_bad() {
  int* p = new int(0);
  Pair s = {{p, p}};
  if (put_read_release(&s, 0, 1, p) == 1) {
    int* q = nullptr;
    *q = 1;
  }
}

// CONTROL: nothing aliases, the summary applies and the call returns the 0 stored in [p]
void distinct_pointers_ok() {
  int* p = new int(0);
  int* q = new int(0);
  int* r = new int(0);
  Pair s = {{q, p}};
  if (put_read_release(&s, 0, 1, r) == 1) {
    int* z = nullptr;
    *z = 1;
  }
  delete p;
  delete r;
}

// FP: [dst] is the pointer deleted through cell [0], and the read is through [p]. The values
// cannot be told apart safely without the order of the write and the delete, so the call is
// treated as unknown and the branch looks reachable.
void FP_deleted_cell_is_dst_ok() {
  int* p = new int(0);
  int* q = new int(0);
  Pair s = {{q, p}};
  if (put_read_release(&s, 0, 1, q) == 1) {
    int* z = nullptr;
    *z = 1;
  }
  delete p;
}

} // namespace alias_invalidated_element
