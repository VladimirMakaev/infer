/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <array>
#include <iterator>

// std::array's end() depends only on the array's address, so calling it again
// on the same array gives the same value. The elements next to it can still
// change between the calls, through the array or through any alias.

namespace std_array_end {

struct Slot {
  bool owner;
  int value;
};

struct Route {
  Slot* rx;
  bool remote;
  bool attached;
};

void retire(Route& route) { route.rx = nullptr; }

bool is_free(const Slot& slot) { return !slot.owner; }

// `paused` is null only when a free slot was found, and then the free slot is
// used instead
struct Service {
  std::array<Slot, 4> slots;
  std::array<Route, 4> routes;
  std::array<unsigned, 4> fifo;
  unsigned count;

  int selected_ok() {
    auto unused = std::find_if(slots.begin(), slots.end(), is_free);
    Route* paused = nullptr;
    if (unused == slots.end()) {
      for (auto& route : routes) {
        if (route.rx && !route.attached) {
          paused = &route;
          break;
        }
      }
    }
    Route* oldest = nullptr;
    for (unsigned i = 0; i < count && i < fifo.size(); ++i) {
      const auto idx = fifo[i];
      if (idx >= routes.size()) {
        continue;
      }
      auto& route = routes[idx];
      if (route.remote && route.attached &&
          (route.rx || unused != slots.end() || paused)) {
        oldest = &route;
        break;
      }
    }
    if (!oldest) {
      return 0;
    }
    auto* slot = oldest->rx;
    if (!slot) {
      if (unused != slots.end()) {
        slot = &*unused;
      } else {
        slot = paused->rx;
        retire(*paused);
      }
    }
    return slot->value;
  }

  // the same with a raw array of routes; the two latent issues the tests list
  // for it come from the raw array and are not reported
  Route raw_routes[4];

  int selected_raw_routes_ok() {
    auto unused = std::find_if(slots.begin(), slots.end(), is_free);
    Route* paused = nullptr;
    if (unused == slots.end()) {
      for (auto& route : raw_routes) {
        if (route.rx && !route.attached) {
          paused = &route;
          break;
        }
      }
    }
    Route* oldest = nullptr;
    for (unsigned i = 0; i < count && i < 4; ++i) {
      auto& route = raw_routes[i];
      if (route.remote && route.attached &&
          (route.rx || unused != slots.end() || paused)) {
        oldest = &route;
        break;
      }
    }
    if (!oldest) {
      return 0;
    }
    auto* slot = oldest->rx;
    if (!slot) {
      if (unused != slots.end()) {
        slot = &*unused;
      } else {
        slot = paused->rx;
        retire(*paused);
      }
    }
    return slot->value;
  }
};

int found_twice_ok(std::array<int, 4>& a) {
  int* found = nullptr;
  int* it = std::find(a.begin(), a.end(), 0);
  if (it != a.end()) {
    found = it;
  }
  if (it != a.end()) {
    return *found;
  }
  return -1;
}

int same_end_ok(std::array<int, 4>& a) {
  int* end = a.end();
  int* null = nullptr;
  if (end != a.end()) {
    return *null;
  }
  return 0;
}

int same_cend_ok(const std::array<int, 4>& a) {
  const int* end = a.cend();
  int* null = nullptr;
  if (end != a.cend()) {
    return *null;
  }
  return 0;
}

int zero_length_end_ok(std::array<int, 0>& a) {
  int* end = a.end();
  int* null = nullptr;
  if (end != a.end()) {
    return *null;
  }
  return 0;
}

int end_after_member_fill_ok(std::array<int*, 4>& a, int* v) {
  int** end = a.end();
  a.fill(v);
  int* null = nullptr;
  if (end != a.end()) {
    return *null;
  }
  return 0;
}

int end_after_index_write_ok(std::array<int*, 4>& a, int* v) {
  int** end = a.end();
  a[0] = v;
  int* null = nullptr;
  if (end != a.end()) {
    return *null;
  }
  return 0;
}

int found_then_index_write_ok(std::array<int, 4>& a) {
  int* found = nullptr;
  int* it = std::find(a.begin(), a.end(), 0);
  if (it != a.end()) {
    found = it;
  }
  a[1] = 5;
  if (it != a.end()) {
    return *found;
  }
  return -1;
}

// a null element replaced by a valid pointer, then read again

int fill_after_data_null_ok() {
  int value = 42;
  std::array<int*, 1> a{};
  *a.data() = nullptr;
  a.fill(&value);
  return **a.data();
}

int index_after_data_null_ok() {
  int value = 42;
  std::array<int*, 1> a{};
  *a.data() = nullptr;
  a[0] = &value;
  return **a.data();
}

int swap_after_data_null_ok() {
  int value = 42;
  std::array<int*, 1> a{};
  std::array<int*, 1> b{};
  *b.data() = &value;
  *a.data() = nullptr;
  a.swap(b);
  return **a.data();
}

int alias_fill_after_begin_ok() {
  int value = 42;
  std::array<int*, 1> a{};
  std::array<int*, 1>* alias = &a;
  *a.begin() = nullptr;
  alias->fill(&value);
  return **a.begin();
}

int delete_then_fill_through_data_ok() {
  int value = 42;
  std::array<int*, 1> a{};
  int* p = new int(1);
  *a.data() = p;
  delete p;
  a.fill(&value);
  return **a.data();
}

int end_minus_one_after_fill_ok() {
  int value = 42;
  std::array<int*, 1> a{};
  *(a.end() - 1) = nullptr;
  a.fill(&value);
  return **(a.end() - 1);
}

int end_minus_one_after_fill_n4_ok() {
  int value = 42;
  std::array<int*, 4> a{};
  *(a.end() - 1) = nullptr;
  a.fill(&value);
  return **(a.end() - 1);
}

int end_minus_one_after_index_write_n4_ok() {
  int value = 42;
  std::array<int*, 4> a{};
  *(a.end() - 1) = nullptr;
  a[3] = &value;
  return **(a.end() - 1);
}

int end_minus_one_after_alias_fill_n4_ok() {
  int value = 42;
  std::array<int*, 4> a{};
  std::array<int*, 4>& alias = a;
  *(a.end() - 1) = nullptr;
  alias.fill(&value);
  return **(a.end() - 1);
}

int delete_then_fill_through_end_ok() {
  int value = 42;
  std::array<int*, 4> a{};
  int* p = new int(1);
  *(a.end() - 1) = p;
  delete p;
  a.fill(&value);
  return **(a.end() - 1);
}

int prev_end_after_fill_ok() {
  int value = 42;
  std::array<int*, 4> a{};
  *std::prev(a.end()) = nullptr;
  a.fill(&value);
  return **std::prev(a.end());
}

int begin_plus_two_after_index_write_ok() {
  int value = 42;
  std::array<int*, 4> a{};
  *(a.begin() + 2) = nullptr;
  a[2] = &value;
  return **(a.begin() + 2);
}

int free_fill_then_end_minus_one_ok() {
  int value = 42;
  std::array<int*, 4> a{};
  *(a.end() - 1) = nullptr;
  std::fill(a.begin(), a.end(), &value);
  return **(a.end() - 1);
}

int free_fill_then_begin_plus_two_ok() {
  int value = 42;
  std::array<int*, 4> a{};
  *(a.begin() + 2) = nullptr;
  std::fill(a.begin(), a.end(), &value);
  return **(a.begin() + 2);
}

// a valid element replaced by null, then tested and dereferenced

int fill_null_then_test_bad() {
  int value = 42;
  std::array<int*, 1> a{};
  *a.data() = &value;
  a.fill(nullptr);
  if (*a.data() == nullptr) {
    int* bad = nullptr;
    return *bad;
  }
  return 0;
}

int end_minus_one_fill_null_bad() {
  int value = 42;
  std::array<int*, 1> a{};
  *(a.end() - 1) = &value;
  a.fill(nullptr);
  if (*(a.end() - 1) == nullptr) {
    int* bad = nullptr;
    return *bad;
  }
  return 0;
}

int end_minus_one_fill_null_n4_bad() {
  int value = 42;
  std::array<int*, 4> a{};
  *(a.end() - 1) = &value;
  a.fill(nullptr);
  if (*(a.end() - 1) == nullptr) {
    int* bad = nullptr;
    return *bad;
  }
  return 0;
}

int free_fill_null_then_end_minus_one_bad() {
  int value = 42;
  std::array<int*, 4> a{};
  *(a.end() - 1) = &value;
  std::fill(a.begin(), a.end(), nullptr);
  if (*(a.end() - 1) == nullptr) {
    int* bad = nullptr;
    return *bad;
  }
  return 0;
}

int held_data_write_bad() {
  std::array<int*, 4> a{};
  int** p = a.data();
  *p = nullptr;
  (void)a.data();
  return **p;
}

// each end() call forgets what is known of the elements next to it, including
// a null stored through a pointer kept from an earlier call
int FN_held_end_minus_one_write_bad() {
  std::array<int*, 4> a{};
  int** last = a.end() - 1;
  *last = nullptr;
  (void)a.end();
  return **last;
}

// controls

int known_null_bad() {
  Route* route = nullptr;
  return route->rx != nullptr;
}

int not_found_bad(std::array<int, 4>& a) {
  int* found = nullptr;
  int* it = std::find(a.begin(), a.end(), 7);
  if (it != a.end()) {
    found = it;
  }
  if (it == a.end()) {
    return *found;
  }
  return 0;
}

int different_arrays_bad() {
  std::array<int, 4> a{};
  std::array<int, 4> b{};
  int* null = nullptr;
  if (a.end() != b.end()) {
    return *null;
  }
  return 0;
}

int* find_or_null(std::array<int, 4>& a, int v) {
  int* it = std::find(a.begin(), a.end(), v);
  if (it == a.end()) {
    return nullptr;
  }
  return it;
}

int find_or_null_deref_bad() {
  std::array<int, 4> a{};
  return *find_or_null(a, 7);
}

// the end() of another class may return a different value each time
struct Ring {
  int* end();
};

int other_class_end_bad(Ring& r) {
  int* end = r.end();
  int* null = nullptr;
  if (end != r.end()) {
    return *null;
  }
  return 0;
}

} // namespace std_array_end
