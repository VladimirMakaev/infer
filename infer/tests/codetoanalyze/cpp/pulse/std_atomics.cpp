/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <atomic>

namespace atomic_test {

void fetch_sub_add_ok() {
  std::atomic<int> a{0};
  int* p = nullptr;
  a.fetch_add(1, std::memory_order_acq_rel);
  a.fetch_add(1);
  a.fetch_sub(1, std::memory_order_acq_rel);
  a.fetch_sub(1);
  int result_zero = a.fetch_sub(1);
  if (result_zero != 0) {
    *p = 42;
  }
}

void pre_increment_decrement_test_ok() {
  std::atomic<int> a{0};
  int* p = nullptr;
  int x = ++a;
  int y = --a;
  if (a != 0 || x != 1 || y != a) {
    *p = 42;
  }
}

void pre_increment_decrement_test_bad() {
  std::atomic<int> a{0};
  int* p = nullptr;
  ++a;
  --a;
  if (a == 0) {
    *p = 42;
  }
}

void post_increment_decrement_test_ok() {
  std::atomic<int> a{0};
  int* p = nullptr;
  int x = a++;
  int y = a--;
  if (a != 0 || x != 0 || y != 1) {
    *p = 42;
  }
}

void load_store_impossible_npe_ok() {
  std::atomic<int> a(0);
  int* p = nullptr;
  a.store(1);
  if (a.load() != 1) {
    *p = 42;
  }
}

void load_store_possible_npe_bad() {
  std::atomic<int> a(0);
  int* p = nullptr;
  a.store(1);
  if (a.load() == 1) {
    *p = 42;
  }
}

void exchange_impossible_npe_ok() {
  std::atomic<int> a(0);
  int* p = nullptr;
  int b = a.exchange(1);
  if (a != 1 || b != 0) {
    *p = 42;
  }
}

void exchange_possible_npe_bad() {
  std::atomic<int> a(0);
  int* p = nullptr;
  int b = a.exchange(1);
  if (a == 1 && b == 0) {
    *p = 42;
  }
}

void FP_compare_exchange_weak_impossible_npe1_ok() {
  std::atomic<int> a(0);
  int b = 0;
  int* p = nullptr;
  int succ = a.compare_exchange_weak(b, 2);
  if (a != 2 || b != 0 || !succ) {
    *p = 42;
  }
}

void compare_exchange_weak_possible_npe1_bad() {
  std::atomic<int> a(0);
  int b = 0;
  int* p = nullptr;
  int succ = a.compare_exchange_weak(b, 2);
  if (a == 2 && b == 0 && succ) {
    *p = 42;
  }
}

void FP_compare_exchange_weak_impossible_npe2_ok() {
  std::atomic<int> a(0);
  int b = 1;
  int* p = nullptr;
  int succ = a.compare_exchange_weak(b, 2);
  if (a != 0 || b != 0 || succ) {
    *p = 42;
  }
}

void compare_exchange_weak_possible_npe2_bad() {
  std::atomic<int> a(0);
  int b = 1;
  int* p = nullptr;
  int succ = a.compare_exchange_weak(b, 2);
  if (a == 0 && b == 0 && !succ) {
    *p = 42;
  }
}

void FP_compare_exchange_strong_impossible_npe1_ok() {
  std::atomic<int> a(0);
  int b = 0;
  int* p = nullptr;
  int succ = a.compare_exchange_strong(b, 2);
  if (a != 2 || b != 0 || !succ) {
    *p = 42;
  }
}

void compare_exchange_strong_possible_npe1_bad() {
  std::atomic<int> a(0);
  int b = 0;
  int* p = nullptr;
  int succ = a.compare_exchange_strong(b, 2);
  if (a == 2 && b == 0 && succ) {
    *p = 42;
  }
}

void FP_compare_exchange_strong_impossible_npe2_ok() {
  std::atomic<int> a(0);
  int b = 1;
  int* p = nullptr;
  int succ = a.compare_exchange_strong(b, 2);
  if (a != 0 || b != 0 || succ) {
    *p = 42;
  }
}

void compare_exchange_strong_possible_npe2_bad() {
  std::atomic<int> a(0);
  int b = 1;
  int* p = nullptr;
  int succ = a.compare_exchange_strong(b, 2);
  if (a == 0 && b == 0 && !succ) {
    *p = 42;
  }
}
} // namespace atomic_test

// An atomic of class type takes its value by address and returns it through an
// extra argument, which is not a memory order.
namespace atomic_class_test {

struct Pair {
  int uid;
  int pid;
};

struct Holder {
  std::atomic<Pair> pair{Pair{0, 0}};
};

Pair get_by_conversion(const Holder& h) { return h.pair; }

int read_after_conversion_ok(const Holder& h) {
  return get_by_conversion(h).pid;
}

Pair get_by_load(const Holder& h) { return h.pair.load(); }

int read_after_load_ok(const Holder& h) { return get_by_load(h).pid; }

Pair get_by_exchange(Holder& h) { return h.pair.exchange(Pair{3, 4}); }

int read_after_exchange_ok(Holder& h) { return get_by_exchange(h).pid; }

Pair get_after_store(Holder& h) {
  h.pair.store(Pair{3, 4});
  return h.pair;
}

int read_after_store_ok(Holder& h) { return get_after_store(h).pid; }

Pair get_from_local_atomic() {
  std::atomic<Pair> a{Pair{1, 2}};
  return a;
}

int read_from_local_atomic_ok() { return get_from_local_atomic().pid; }

Pair get_half_copy(const Holder& h) {
  Pair p;
  p.uid = h.pair.load().uid;
  return p;
}

int read_half_copy_bad(const Holder& h) { return get_half_copy(h).pid; }

Pair get_partial_through_atomic() {
  Pair u;
  u.uid = 1;
  std::atomic<Pair> a{u};
  return a;
}

int read_partial_through_atomic_bad() {
  return get_partial_through_atomic().pid;
}

struct Bytes {
  unsigned char initialized;
  unsigned char uninitialized;
};

int read_partial_bytes_after_store_bad() {
  std::atomic<Bytes> a{Bytes{1, 2}};
  Bytes value;
  value.initialized = 1;
  a.store(value);
  return a.load().uninitialized + 0;
}

int read_previous_value_after_exchange_ok() {
  std::atomic<Pair> a{Pair{1, 2}};
  Pair value;
  value.uid = 3;
  Pair previous = a.exchange(value);
  return previous.pid;
}

struct Box {
  int* p;
};

void null_field_through_atomic_bad() {
  std::atomic<Box> a{Box{nullptr}};
  Box b = a;
  *b.p = 42;
}

void exchanged_value_read_after_success_bad() {
  int live = 0;
  std::atomic<Box> a{Box{&live}};
  Box expected{&live};
  if (a.compare_exchange_strong(expected, Box{nullptr})) {
    *a.load().p = 42;
  }
}

void exchanged_value_read_after_success_ok() {
  int live = 0;
  std::atomic<Box> a{Box{nullptr}};
  Box expected{nullptr};
  if (a.compare_exchange_strong(expected, Box{&live})) {
    *a.load().p = 42;
  }
}

void expected_value_read_after_failure_bad() {
  int live = 0;
  std::atomic<Box> a{Box{nullptr}};
  Box expected{&live};
  if (!a.compare_exchange_weak(expected, Box{&live})) {
    *expected.p = 42;
  }
}

void expected_value_read_after_failure_ok() {
  int live = 0;
  std::atomic<Box> a{Box{&live}};
  Box expected{nullptr};
  if (!a.compare_exchange_weak(expected, Box{nullptr})) {
    *expected.p = 42;
  }
}

struct Slots {
  int* data[2];
};

void null_array_element_through_atomic_bad() {
  int live = 0;
  std::atomic<Slots> a{Slots{{&live, nullptr}}};
  *a.load().data[1] = 42;
}

void store_allocated_element(std::atomic<Slots>& a) {
  a.store(Slots{{new int(1), nullptr}});
}

void release_array_element_through_atomic_ok() {
  std::atomic<Slots> a{Slots{{nullptr, nullptr}}};
  store_allocated_element(a);
  delete a.load().data[0];
}

void store_partial_bytes(std::atomic<Bytes>& a) {
  Bytes value;
  value.initialized = 1;
  a.store(value);
}

int read_partial_stored_by_callee_bad() {
  std::atomic<Bytes> a{Bytes{1, 2}};
  store_partial_bytes(a);
  return a.load().uninitialized + 0;
}

Bytes copy_out(std::atomic<Bytes>& a) { return a; }

// the callee's summary does not know whether the caller's value is initialized
int FN_read_partial_copied_by_callee_bad() {
  Bytes value;
  value.initialized = 1;
  std::atomic<Bytes> a{value};
  return copy_out(a).uninitialized + 0;
}

int read_initialized_copied_by_callee_ok() {
  std::atomic<Bytes> a{Bytes{1, 2}};
  return copy_out(a).uninitialized + 0;
}

void null_pointer_by_conversion_bad() {
  std::atomic<int*> a{nullptr};
  int* p = a;
  *p = 42;
}

void use_after_delete_through_atomic_bad() {
  int* p = new int(1);
  std::atomic<int*> a{p};
  delete p;
  *a.load() = 2;
}

void leak_through_atomic_bad() { std::atomic<int*> a{new int(1)}; }

struct Fields {
  int data;
  int method() const { return 0; }
};

void member_pointer_null_bad() {
  std::atomic<int Fields::*> a{nullptr};
  int* p = nullptr;
  if (a.load() == nullptr) {
    *p = 42;
  }
}

void member_pointer_non_null_ok() {
  std::atomic<int Fields::*> a{nullptr};
  int* p = nullptr;
  if (a.load() != nullptr) {
    *p = 42;
  }
}

void method_pointer_null_bad() {
  std::atomic<int (Fields::*)() const> a{nullptr};
  int* p = nullptr;
  if (a.load() == nullptr) {
    *p = 42;
  }
}

void method_pointer_non_null_ok() {
  std::atomic<int (Fields::*)() const> a{nullptr};
  int* p = nullptr;
  if (a.load() != nullptr) {
    *p = 42;
  }
}

} // namespace atomic_class_test
