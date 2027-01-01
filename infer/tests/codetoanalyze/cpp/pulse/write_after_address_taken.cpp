/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdint>
#include <cstdlib>

// A local is assigned after its address was stored: in an aggregate, in
// another local, in a reference, or by a callee. Reads through the stored
// address must see the assigned value, so the local stays in scope until its
// last assignment even when it is not read again directly.

namespace write_after_address_taken {

struct PP {
  int** pp;
};

struct Holder {
  int** slot;
};

void keep(Holder* h, int** a) { h->slot = a; }

void set_ptr(int** a, int* v) { *a = v; }

int read_through(PP* h) { return **h->pp; }

int aggregate_later_bad() {
  int x = 0;
  int* p = nullptr;
  int* q = nullptr;
  PP h{&p};
  p = &x;
  if (*h.pp != nullptr) {
    return *q;
  }
  return 0;
}

int aggregate_later_ok() {
  int x = 0;
  int* p = nullptr;
  int* q = nullptr;
  PP h{&p};
  p = &x;
  if (*h.pp == nullptr) {
    return *q;
  }
  return 0;
}

int pointer_to_pointer_later_bad() {
  int x = 0;
  int* p = nullptr;
  int* q = nullptr;
  int** pp = &p;
  p = &x;
  if (*pp != nullptr) {
    return *q;
  }
  return 0;
}

int pointer_to_pointer_later_ok() {
  int x = 0;
  int* p = nullptr;
  int* q = nullptr;
  int** pp = &p;
  p = &x;
  if (*pp == nullptr) {
    return *q;
  }
  return 0;
}

int reference_later_bad() {
  int x = 0;
  int* p = nullptr;
  int* q = nullptr;
  int*& r = p;
  p = &x;
  if (r != nullptr) {
    return *q;
  }
  return 0;
}

int reference_later_ok() {
  int x = 0;
  int* p = nullptr;
  int* q = nullptr;
  int*& r = p;
  p = &x;
  if (r == nullptr) {
    return *q;
  }
  return 0;
}

int int_later_bad() {
  int v = 0;
  int* q = nullptr;
  int* a = &v;
  v = 1;
  if (*a == 1) {
    return *q;
  }
  return 0;
}

int int_later_ok() {
  int v = 0;
  int* q = nullptr;
  int* a = &v;
  v = 1;
  if (*a == 0) {
    return *q;
  }
  return 0;
}

int stored_by_callee_later_bad() {
  int x = 0;
  int* p = nullptr;
  int* q = nullptr;
  Holder h;
  keep(&h, &p);
  p = &x;
  if (*h.slot != nullptr) {
    return *q;
  }
  return 0;
}

int callee_reads_later_bad() {
  int x = 0;
  int* p = &x;
  PP h{&p};
  p = nullptr;
  return read_through(&h);
}

int callee_reads_later_ok() {
  int x = 0;
  int* p = nullptr;
  PP h{&p};
  p = &x;
  return read_through(&h);
}

int written_on_one_branch_bad(bool b) {
  int x = 0;
  int* p = nullptr;
  int* q = nullptr;
  PP h{&p};
  if (b) {
    p = &x;
  }
  if (*h.pp != nullptr) {
    return *q;
  }
  return 0;
}

int also_read_directly_bad() {
  int x = 0;
  int* p = nullptr;
  int* q = nullptr;
  PP h{&p};
  p = &x;
  if (p != nullptr && *h.pp != nullptr) {
    return *q;
  }
  return 0;
}

// a local declared in a loop body is a new object in each iteration
int loop_body_local_ok(int n) {
  int x = 0;
  int* q = nullptr;
  int total = 0;
  for (int i = 0; i < n; i++) {
    int* p = nullptr;
    PP h{&p};
    p = &x;
    if (*h.pp == nullptr) {
      total += *q;
    }
  }
  return total;
}

int write_before_address_taken_bad() {
  int x = 0;
  int* p = nullptr;
  int* q = nullptr;
  p = &x;
  PP h{&p};
  if (*h.pp != nullptr) {
    return *q;
  }
  return 0;
}

int write_through_stored_address_bad() {
  int x = 0;
  int* p = nullptr;
  int* q = nullptr;
  PP h{&p};
  *h.pp = &x;
  if (p != nullptr) {
    return *q;
  }
  return 0;
}

int write_by_callee_bad() {
  int x = 0;
  int* p = nullptr;
  int* q = nullptr;
  PP h{&p};
  set_ptr(&p, &x);
  if (*h.pp != nullptr) {
    return *q;
  }
  return 0;
}

int formal_written_after_address_taken_bad(int* p) {
  int x = 0;
  int* q = nullptr;
  PP h{&p};
  p = &x;
  if (*h.pp != nullptr) {
    return *q;
  }
  return 0;
}

int overwritten_without_address_taken_bad() {
  int x = 0;
  int* p = &x;
  p = nullptr;
  return *p;
}

int leak_overwritten_after_address_taken_bad() {
  int* p = (int*)malloc(sizeof(int));
  PP h{&p};
  p = nullptr;
  return h.pp != nullptr;
}

int freed_copy_overwritten_after_address_taken_ok() {
  int* p = (int*)malloc(sizeof(int));
  PP h{&p};
  int* copy = p;
  p = nullptr;
  free(copy);
  return h.pp != nullptr;
}

// two declarators in one statement: the declaration of [p] comes after other
// instructions in the same node
int multi_declarator_in_loop_ok(int n) {
  int x = 0;
  int total = 0;
  for (int i = 0; i < n; i++) {
    int k = i, *p = nullptr;
    PP h{&p};
    p = &x;
    total += k + **h.pp;
  }
  return total;
}

int loop_first_iteration_bad() {
  int value = 0;
  int* alias = &value;
  int* null = nullptr;
  for (int i = 0; i < 6; ++i) {
    value = i == 1 ? 0 : 1;
    if (*alias == 0) {
      return *null;
    }
  }
  return 0;
}

int loop_no_failure_ok() {
  int value = 0;
  int* alias = &value;
  int* null = nullptr;
  for (int i = 0; i < 6; ++i) {
    value = 1;
    if (*alias == 0) {
      return *null;
    }
  }
  return 0;
}

// FN_: the failing iteration lies past the loop iterations Pulse explores by
// default; the same loop read directly is missed too (below)
int FN_loop_fourth_iteration_bad() {
  int value = 0;
  int* alias = &value;
  int* null = nullptr;
  for (int i = 0; i < 6; ++i) {
    value = i == 4 ? 0 : 1;
    if (*alias == 0) {
      return *null;
    }
  }
  return 0;
}

int FN_loop_fourth_iteration_direct_bad() {
  int value = 0;
  int* null = nullptr;
  for (int i = 0; i < 6; ++i) {
    value = i == 4 ? 0 : 1;
    if (value == 0) {
      return *null;
    }
  }
  return 0;
}

// FN_: the second iteration reads an uninitialized value, but without an
// initializer the declaration does not start a new object for the analysis,
// so the local keeps the previous iteration's value
int FN_loop_local_without_initializer_bad() {
  int* null = nullptr;
  for (int i = 0; i < 2; ++i) {
    int value;
    int* alias = &value;
    if (i == 1 && *alias == 0) {
      return *null;
    }
    value = 1;
  }
  return 0;
}

// FN_/FP_: an address kept only as an integer does not count as taken, so the
// assignment still goes to a new cell
int FN_address_kept_as_integer_bad() {
  int x = 0;
  int* p = nullptr;
  auto bits = reinterpret_cast<std::uintptr_t>(&p);
  p = &x;
  auto** alias = reinterpret_cast<int**>(bits);
  int* q = nullptr;
  return *alias == &x ? *q : 0;
}

int FP_address_kept_as_integer_ok() {
  int x = 0;
  int* p = nullptr;
  auto bits = reinterpret_cast<std::uintptr_t>(&p);
  p = &x;
  auto** alias = reinterpret_cast<int**>(bits);
  int* q = nullptr;
  return *alias == nullptr ? *q : 0;
}

} // namespace write_after_address_taken
