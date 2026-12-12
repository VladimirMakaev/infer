/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <memory>
#include <utility>
#include <vector>

// The searches of std::ranges::find_if, and of std::find_if over a vector whose iterators are raw
// pointers, see the elements of the vector they search.

namespace folly {
// declarations only, so that the models of folly::fbvector apply
template <class T, class Allocator = std::allocator<T>>
class fbvector {
 public:
  fbvector();
  ~fbvector();
  T* begin();
  T* end();
  void push_back(const T& value);
  void push_back(T&& value);
  void pop_back();
  T& operator[](unsigned long n);

 private:
  T* b_;
  T* e_;
  T* z_;
};
} // namespace folly

namespace vector_ranges_find {

struct Cached {
  int target;
  int stamp;
};

struct Entry {
  int target;
  int value;
};

template <class V>
Cached* ranges_find(V& v, int k) {
  auto it = std::ranges::find_if(v, [k](const Cached& c) { return c.target == k; });
  return it == v.end() ? nullptr : &*it;
}

template <class V>
Cached* ranges_find_iterators(V& v, int k) {
  auto it =
      std::ranges::find_if(v.begin(), v.end(), [k](const Cached& c) { return c.target == k; });
  return it == v.end() ? nullptr : &*it;
}

template <class V>
Cached* classic_find(V& v, int k) {
  auto it = std::find_if(v.begin(), v.end(), [k](const Cached& c) { return c.target == k; });
  return it == v.end() ? nullptr : &*it;
}

void vector_ranges_find_ok(int k) {
  std::vector<Cached> v;
  v.push_back({k, 0});
  ranges_find(v, k)->stamp = 1;
}

void vector_ranges_find_iterators_ok(int k) {
  std::vector<Cached> v;
  v.push_back({k, 0});
  ranges_find_iterators(v, k)->stamp = 1;
}

void fbvector_classic_find_ok(int k) {
  folly::fbvector<Cached> v;
  v.push_back({k, 0});
  classic_find(v, k)->stamp = 1;
}

void fbvector_ranges_find_ok(int k) {
  folly::fbvector<Cached> v;
  v.push_back({k, 0});
  ranges_find(v, k)->stamp = 1;
}

void vector_ranges_find_const_ok(int k) {
  std::vector<Cached> v;
  v.push_back({k, 0});
  const std::vector<Cached>& cv = v;
  auto it = std::ranges::find_if(cv, [k](const Cached& c) { return c.target == k; });
  const Cached* c = it == cv.end() ? nullptr : &*it;
  int stamp = c->stamp;
  (void)stamp;
}

// a predicate parameter that holds every value of the element
void widening_predicate_ok() {
  std::vector<int> v;
  v.push_back(7);
  auto it = std::find_if(v.begin(), v.end(), [](long x) { return x == 7; });
  int* p = it == v.end() ? nullptr : &*it;
  *p = 1;
}

void fbvector_second_of_two_ok(int k) {
  folly::fbvector<Cached> v;
  v.push_back({k + 1, 0});
  v.push_back({k, 0});
  ranges_find(v, k)->stamp = 1;
}

// the shape of the paired registries: a key is registered in two append-only vectors, the owning
// one of unique_ptrs, and later looked up again through member functions
class State {
  folly::fbvector<std::unique_ptr<Entry>> entries;
  folly::fbvector<Cached> targets;

 public:
  Entry* entry(int k) {
    auto it = std::ranges::find_if(
        entries, [k](const std::unique_ptr<Entry>& e) { return e->target == k; });
    return it == entries.end() ? nullptr : it->get();
  }
  Cached* cache(int k) { return ranges_find(targets, k); }
  void ensure(int k) {
    if (entry(k) != nullptr) {
      return;
    }
    targets.push_back({k, 0});
    entries.push_back(std::make_unique<Entry>(Entry{k, 0}));
  }
  void refresh(Entry& e) { ++cache(e.target)->stamp; }
  void known(int k) {
    ensure(k);
    Entry* e = entry(k);
    if (e == nullptr) {
      return;
    }
    refresh(*e);
    ++entry(k)->value;
  }
};

void paired_registries_ok(int k) {
  State state;
  state.known(k);
}

// a generic lambda in a function template: one closure type for all the instantiations
template <class V>
auto* generic_find(V& v, int k) {
  auto it = std::find_if(v.begin(), v.end(), [k](const auto& e) { return e.target == k; });
  return it == v.end() ? nullptr : &*it;
}

struct Owning {
  int target;
  std::shared_ptr<int> payload;
  int stamp;
};

void generic_lambda_ok(int k) {
  std::vector<Cached> v;
  v.push_back({k, 0});
  generic_find(v, k)->stamp = 1;
}

// The closure type lists the call operator of the instantiation above only, which is then called on
// this element too, as before the search checked the element type: the issue stays latent.
void generic_lambda_other_element_latent(int k) {
  std::vector<Owning> v;
  Owning o{k, nullptr, 0};
  v.push_back(std::move(o));
  generic_find(v, k)->stamp = 1;
}

// controls

void vector_ranges_missing_bad() {
  std::vector<Cached> v;
  v.push_back({3, 0});
  ranges_find(v, 4)->stamp = 1;
}

void fbvector_classic_missing_bad() {
  folly::fbvector<Cached> v;
  v.push_back({3, 0});
  classic_find(v, 4)->stamp = 1;
}

void fbvector_ranges_empty_bad() {
  folly::fbvector<Cached> v;
  ranges_find(v, 3)->stamp = 1;
}

// a match at index 0 is begin() itself
void fbvector_found_first_is_begin_bad() {
  folly::fbvector<Cached> v;
  v.push_back({3, 0});
  Cached* found = classic_find(v, 3);
  if (found == v.begin()) {
    int* p = nullptr;
    *p = 1;
  }
}

// the predicate converts the element: 256 becomes 0 and is found
void narrowing_predicate_bad() {
  std::vector<int> v;
  v.push_back(256);
  auto it =
      std::find_if(v.begin(), v.end(), [](unsigned char x) { return x == 0; });
  if (it != v.end()) {
    int* p = nullptr;
    *p = 1;
  }
}

// the element is gone again: the search sees the vector's size at its end()
void fbvector_popped_find_bad() {
  folly::fbvector<Cached> v;
  v.push_back({3, 0});
  v.pop_back();
  classic_find(v, 3)->stamp = 1;
}

// begin() and end() of an emptied vector are equal
void fbvector_popped_begin_is_end_bad() {
  folly::fbvector<Cached> v;
  v.push_back({3, 0});
  v.pop_back();
  if (v.begin() == v.end()) {
    int* p = nullptr;
    *p = 1;
  }
}

// the looked-up key differs from the registered one on every execution
void paired_registries_next_key_cache_bad(int k) {
  State state;
  state.ensure(k);
  ++state.cache(k + 1)->stamp;
}

void paired_registries_next_key_entry_bad(int k) {
  State state;
  state.ensure(k);
  ++state.entry(k + 1)->value;
}

struct Registry {
  std::vector<Cached> targets;
  void add(int k) { targets.push_back({k, 0}); }
  Cached* find(int k) { return classic_find(targets, k); }
};

void registry_next_key_bad(int k) {
  Registry r;
  r.add(k);
  r.find(k + 1)->stamp = 1;
}

void paired_registries_unregistered_bad() {
  State state;
  state.ensure(3);
  ++state.cache(4)->stamp;
}

struct Slot {
  int* value;
  int key;
};

// a write through the found pointer goes to another cell than v[0] reads, as for vector iterators
// (vector_iterator_index_read.cpp)
void FP_fbvector_found_write_then_index_ok(int k) {
  int x = 0;
  folly::fbvector<Slot> v;
  v.push_back({nullptr, k});
  Slot* s = std::find_if(v.begin(), v.end(), [k](const Slot& e) { return e.key == k; });
  if (s == v.end()) {
    return;
  }
  s->value = &x;
  *v[0].value = 1;
}

// a search over a plain array is left to the library code, which does not find
// the element either
void FP_array_find_ok(int k) {
  Cached a[1] = {{k, 0}};
  auto it = std::find_if(a, a + 1, [k](const Cached& c) { return c.target == k; });
  if (it == a + 1) {
    int* p = nullptr;
    *p = 1;
  }
}

// a projection other than the identity is not followed
void FP_vector_ranges_projection_ok(int k) {
  std::vector<Cached> v;
  v.push_back({k, 0});
  auto it = std::ranges::find_if(v, [k](int t) { return t == k; }, &Cached::target);
  Cached* c = it == v.end() ? nullptr : &*it;
  c->stamp = 1;
}

} // namespace vector_ranges_find
