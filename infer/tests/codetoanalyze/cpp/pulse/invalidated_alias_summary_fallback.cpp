/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <vector>

// Two cells of one array that are one address in the caller. `remove_at(i)` reads element `i`
// and then erases `begin() + i`, which invalidates the `begin()` element without reading it.
// Called with 0, the element cell and the `begin()` cell are one address, and no alias
// specialization can express that, since the path goes through an array index. Only one of the
// two callee values is in the callee's heap, the other is only invalidated, and the erase is of
// the first element, so it invalidates the references to every element: the summary still applies
// and the caller keeps what the callee established, `flag` is 1 after the call.

namespace invalidated_alias_summary_fallback {

struct Elem {
  int k;
};

struct Owner {
  std::vector<Elem> items;
  int flag;

  void remove_at(int i) {
    int k = items[i].k; // reads element i
    flag = 1 + (k - k); // always 1, and keeps the read live
    items.erase(items.begin() + i);
  }

  // both elements read: both callee values are in the callee's heap
  void read_element_and_first(int i) {
    int k = items[i].k + items[0].k;
    flag = 1 + (k - k);
  }

  void flag_written_by_aliasing_callee_ok() {
    if (!items.empty()) {
      flag = 0;
      remove_at(0);
      if (flag == 0) {
        int* q = nullptr;
        *q = 1; // unreachable: remove_at sets flag to 1
      }
    }
  }

  // Reported as latent: the summary brings the erase model's condition on the receiver's vector,
  // a value from this method's pre. `flag_written_by_aliasing_callee_local_bad` below is the
  // manifest version.
  void flag_written_by_aliasing_callee_bad() {
    if (!items.empty()) {
      flag = 0;
      remove_at(0);
      if (flag == 1) {
        int* q = nullptr;
        *q = 1;
      }
    }
  }

  // Control: element 1 and begin() are different cells, so there is no aliased pair, the summary
  // applies and the unreachable dereference stays silent.
  void flag_written_by_non_aliasing_callee_ok() {
    if (items.size() > 1) {
      flag = 0;
      remove_at(1);
      if (flag == 0) {
        int* q = nullptr;
        *q = 1;
      }
    }
  }
};

void flag_written_by_aliasing_callee_local_bad() {
  Owner o;
  o.items.push_back(Elem{1});
  o.flag = 0;
  o.remove_at(0);
  if (o.flag == 1) {
    int* q = nullptr;
    *q = 1;
  }
}

// the erase in the callee invalidated the element the caller still points to
int element_read_after_aliasing_callee_bad() {
  Owner o;
  o.items.push_back(Elem{1});
  Elem* e = &o.items[0];
  o.remove_at(0);
  return e->k;
}

// Known false positive. Both callee values are in the callee's heap: it read two cells it took
// to be distinct, so the summary cannot be applied and the call is treated as unknown, which
// forgets `flag`.
void FP_flag_written_by_callee_reading_both_cells_ok() {
  Owner o;
  o.items.push_back(Elem{1});
  o.flag = 0;
  o.read_element_and_first(0);
  if (o.flag == 0) {
    int* q = nullptr;
    *q = 1;
  }
}

// The erase is at index 1 and the aliased read at index 0, so element 0 is before the erased
// position and stays valid. The erase does not start at the first element, so applying the summary
// would invalidate element 0 as well: the call stays unknown, as without an alias specialization.
int read_and_erase(std::vector<Elem>& v, int read_index, int erase_index) {
  int k = v[read_index].k;
  v.erase(v.begin() + erase_index);
  return k;
}

int prefix_element_read_after_aliasing_erase_ok() {
  std::vector<Elem> v;
  v.push_back(Elem{10});
  v.push_back(Elem{20});
  Elem* first = &v[0];
  read_and_erase(v, 0, 1);
  return first->k;
}

void prefix_element_read_after_aliasing_erase_then_null_bad() {
  std::vector<Elem> v;
  v.push_back(Elem{10});
  v.push_back(Elem{20});
  Elem* first = &v[0];
  read_and_erase(v, 0, 1);
  int k = first->k;
  int* q = nullptr;
  *q = k;
}

// An empty range erases nothing, wherever it starts, so element 0 stays valid. The erase model does
// not look at the end of a range, so only a single-element erase counts as starting at the first
// element: the call stays unknown.
int read_and_erase_empty_range(std::vector<Elem>& v, int i) {
  int k = v[i].k;
  auto it = v.begin() + i;
  v.erase(it, it);
  return k;
}

int element_read_after_aliasing_empty_erase_ok() {
  std::vector<Elem> v;
  v.push_back(Elem{10});
  v.push_back(Elem{20});
  Elem* first = &v[0];
  read_and_erase_empty_range(v, 0);
  return first->k;
}

void element_read_after_aliasing_empty_erase_then_null_bad() {
  std::vector<Elem> v;
  v.push_back(Elem{10});
  v.push_back(Elem{20});
  Elem* first = &v[0];
  read_and_erase_empty_range(v, 0);
  int k = first->k;
  int* q = nullptr;
  *q = k;
}

int read_and_erase_range(std::vector<Elem>& v, int i) {
  int k = v[i].k;
  v.erase(v.begin() + i, v.begin() + i + 1);
  return k;
}

// Known false negative: as above, a range erase keeps the call unknown, even a nonempty one.
int FN_element_read_after_aliasing_range_erase_bad() {
  std::vector<Elem> v;
  v.push_back(Elem{10});
  Elem* first = &v[0];
  read_and_erase_range(v, 0);
  return first->k;
}

// The erase of `a` starts at its first element, but the erase of `b` does not, so `b[0]` stays
// valid. Applying the summary would invalidate every element of `b` known to the caller, so the call
// stays unknown.
int read_and_erase_two(std::vector<Elem>& a, std::vector<Elem>& b, int i) {
  int k = a[i].k;
  a.erase(a.begin() + i);
  b.erase(b.begin() + 1);
  return k;
}

int other_vector_prefix_read_after_aliasing_erase_ok() {
  std::vector<Elem> a;
  a.push_back(Elem{10});
  std::vector<Elem> b;
  b.push_back(Elem{20});
  b.push_back(Elem{30});
  Elem* first = &b[0];
  read_and_erase_two(a, b, 0);
  return first->k;
}

void other_vector_prefix_read_after_aliasing_erase_then_null_bad() {
  std::vector<Elem> a;
  a.push_back(Elem{10});
  std::vector<Elem> b;
  b.push_back(Elem{20});
  b.push_back(Elem{30});
  Elem* first = &b[0];
  read_and_erase_two(a, b, 0);
  int k = first->k;
  int* q = nullptr;
  *q = k;
}

// Known false negative: for the same reason, the erased element of `a` is not reported.
int FN_erased_element_read_after_two_erases_bad() {
  std::vector<Elem> a;
  a.push_back(Elem{10});
  std::vector<Elem> b;
  b.push_back(Elem{20});
  b.push_back(Elem{30});
  Elem* first = &a[0];
  read_and_erase_two(a, b, 0);
  return first->k;
}

} // namespace invalidated_alias_summary_fallback
