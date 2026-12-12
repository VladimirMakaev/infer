/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <iterator>
#include <memory>
#include <vector>

// The container's iterator shape, as in fbvector.cpp: `iterator` is a raw pointer, so its reverse
// iterators are `std::reverse_iterator` over a pointer and their base `current` is a pointer,
// not an iterator object. libc++'s reverse_iterator also keeps a second copy of the base, so a
// local reverse iterator has two scalar fields that Pulse tracks until they are written. The file
// stays C++11: the pulse-11 suite compiles it too.

namespace folly {

template <class T, class Allocator = std::allocator<T>>
class fbvector {
  T* b_ = nullptr;
  T* e_ = nullptr;

 public:
  using iterator = T*;
  using const_iterator = const T*;
  using reverse_iterator = std::reverse_iterator<iterator>;
  using const_reverse_iterator = std::reverse_iterator<const_iterator>;

  fbvector() = default;
  ~fbvector() = default;

  iterator begin() noexcept { return b_; }
  iterator end() noexcept { return e_; }
  const_iterator begin() const noexcept { return b_; }
  const_iterator end() const noexcept { return e_; }
  reverse_iterator rbegin() noexcept { return reverse_iterator(end()); }
  reverse_iterator rend() noexcept { return reverse_iterator(begin()); }
  const_reverse_iterator rbegin() const noexcept {
    return const_reverse_iterator(end());
  }
  const_reverse_iterator rend() const noexcept {
    return const_reverse_iterator(begin());
  }
};

} // namespace folly

namespace fbvector_reverse {

struct Item {
  int value;
  int weight;
};

// A wrapper whose begin and end hand back the container's reverse iterators by value, an
// alternative to C++20's reverse view.
template <class C>
struct Reversed {
  C& container;
  explicit Reversed(C& c) : container(c) {}
  auto begin() noexcept -> decltype(container.rbegin()) { return container.rbegin(); }
  auto end() noexcept -> decltype(container.rend()) { return container.rend(); }
};

template <class C>
Reversed<C> reversed(C& c) {
  return Reversed<C>(c);
}

int sum_reversed_ok(folly::fbvector<Item>& items) {
  int sum = 0;
  for (auto& item : reversed(items)) {
    sum += item.value;
  }
  return sum;
}

int sum_reversed_const_ok(const folly::fbvector<Item>& items) {
  int sum = 0;
  for (const auto& item : reversed(items)) {
    sum += item.value;
  }
  return sum;
}

folly::fbvector<Item>::reverse_iterator last_of(folly::fbvector<Item>& items) {
  return items.rbegin();
}

int last_value_through_helper_ok(folly::fbvector<Item>& items) {
  auto it = last_of(items);
  return it != items.rend() ? it->value : 0;
}

int sum_direct_ok(folly::fbvector<Item>& items) {
  int sum = 0;
  for (auto it = items.rbegin(); it != items.rend(); ++it) {
    sum += it->weight;
  }
  return sum;
}

int sum_std_vector_reversed_ok(std::vector<Item>& items) {
  int sum = 0;
  for (auto& item : reversed(items)) {
    sum += item.value;
  }
  return sum;
}

// A reverse iterator whose constructor forgets its base, which the comparison then reads.
template <class It>
class ForgetfulReverse {
  It t_;
  It current;

 public:
  explicit ForgetfulReverse(It x) : t_(x) {}
  bool operator!=(const ForgetfulReverse& other) const { return current != other.current; }
  decltype(*It()) operator*() const { return *t_; }
  ForgetfulReverse& operator++() {
    --t_;
    return *this;
  }
};

struct Forgetful {
  Item* b_;
  Item* e_;
  ForgetfulReverse<Item*> rbegin() { return ForgetfulReverse<Item*>(e_); }
  ForgetfulReverse<Item*> rend() { return ForgetfulReverse<Item*>(b_); }
};

int sum_forgetful_reversed_bad(Forgetful& items) {
  int sum = 0;
  for (auto& item : reversed(items)) {
    sum += item.value;
  }
  return sum;
}

} // namespace fbvector_reverse
