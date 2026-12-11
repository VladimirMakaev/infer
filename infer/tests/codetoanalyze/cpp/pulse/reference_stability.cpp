/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <algorithm>
#include <initializer_list>
#include <unordered_map>
#include <utility>
#include <type_traits>

// Keep a simplified skeleton of F14 maps for testing.
namespace folly {
struct F14HashToken {};

namespace f14::detail {
template <typename ValuePtr>
struct ValueContainerIterator {
  using pointee = typename std::pointer_traits<ValuePtr>::element_type;
  using pointer = ValuePtr;
  using reference = pointee&;

  reference operator*() const;
  pointer operator->() const;
  ValueContainerIterator& operator++();
  friend bool operator==(ValueContainerIterator const& lhs,
                         ValueContainerIterator const& rhs);
  friend bool operator!=(ValueContainerIterator const& lhs,
                         ValueContainerIterator const& rhs);
};

template <typename ValuePtr>
struct VectorContainerIterator {
  using pointee = typename std::pointer_traits<ValuePtr>::element_type;
  using pointer = ValuePtr;
  using reference = pointee&;

  reference operator*() const;
  pointer operator->() const;
  VectorContainerIterator& operator++();
  friend bool operator==(VectorContainerIterator const& lhs,
                         VectorContainerIterator const& rhs);
  friend bool operator!=(VectorContainerIterator const& lhs,
                         VectorContainerIterator const& rhs);
};

template <typename Key, typename Mapped, typename Iter, typename ConstIter>
struct F14BasicMap {
  using key_type = Key;
  using mapped_type = Mapped;
  using value_type = std::pair<const Key, Mapped>;
  using size_type = std::size_t;
  using iterator = Iter;
  using const_iterator = ConstIter;

  F14BasicMap() noexcept;

  explicit F14BasicMap(std::size_t initialCapacity);

  template <typename InputIt>
  F14BasicMap(InputIt first, InputIt last, std::size_t initialCapacity = 0);

  F14BasicMap(F14BasicMap const& rhs);

  F14BasicMap(F14BasicMap&& rhs);

  F14BasicMap(std::initializer_list<value_type> init,
              std::size_t initialCapacity = 0);

  F14BasicMap& operator=(F14BasicMap const&);

  F14BasicMap& operator=(F14BasicMap&&);

  F14BasicMap& operator=(std::initializer_list<value_type> ilist);

  iterator begin() noexcept;
  const_iterator begin() const noexcept;
  const_iterator cbegin() const noexcept;
  iterator end() noexcept;
  const_iterator end() const noexcept;
  const_iterator cend() const noexcept;

  void clear() noexcept;

  std::pair<iterator, bool> insert(value_type const& value);
  std::pair<iterator, bool> insert(value_type&& value);
  iterator insert(const_iterator /*hint*/, value_type const& value);
  iterator insert(const_iterator /*hint*/, value_type&& value);

  template <class... Args>
  iterator emplace_hint(const_iterator /*hint*/, Args&&... args);

  template <class InputIt>
  void insert(InputIt first, InputIt last);
  void insert(std::initializer_list<value_type> ilist);

  template <typename M>
  std::pair<iterator, bool> insert_or_assign(key_type const& key, M&& obj);

  template <typename M>
  std::pair<iterator, bool> insert_or_assign(key_type&& key, M&& obj);

  template <typename M>
  std::pair<iterator, bool> insert_or_assign(F14HashToken const& token,
                                             key_type const& key,
                                             M&& obj);

  template <typename M>
  std::pair<iterator, bool> insert_or_assign(F14HashToken const& token,
                                             key_type&& key,
                                             M&& obj);

  template <typename M>
  iterator insert_or_assign(const_iterator /*hint*/,
                            key_type const& key,
                            M&& obj);

  template <typename M>
  iterator insert_or_assign(const_iterator /*hint*/, key_type&& key, M&& obj);

  template <typename... Args>
  std::pair<iterator, bool> emplace(Args&&... args);

  template <typename... Args>
  std::pair<iterator, bool> try_emplace(key_type const& key, Args&&... args);

  template <typename... Args>
  std::pair<iterator, bool> try_emplace(key_type&& key, Args&&... args);

  template <typename... Args>
  std::pair<iterator, bool> try_emplace_token(F14HashToken const& token,
                                              key_type const& key,
                                              Args&&... args);

  template <typename... Args>
  std::pair<iterator, bool> try_emplace_token(F14HashToken const& token,
                                              key_type&& key,
                                              Args&&... args);

  template <typename... Args>
  iterator try_emplace(const_iterator /*hint*/,
                       key_type const& key,
                       Args&&... args);

  template <typename... Args>
  iterator try_emplace(const_iterator /*hint*/, key_type&& key, Args&&... args);

  iterator erase(const_iterator pos);

  iterator erase(iterator pos);

  iterator erase(const_iterator first, const_iterator last);

  size_type erase(key_type const& key);
  template <typename K> size_type erase(K const& key); // heterogeneous
  template <typename BeforeDestroy>
  iterator eraseInto(const_iterator pos, BeforeDestroy&& beforeDestroy);

  template <typename BeforeDestroy>
  iterator eraseInto(iterator pos, BeforeDestroy&& beforeDestroy);

  template <typename BeforeDestroy>
  iterator eraseInto(const_iterator first,
                     const_iterator last,
                     BeforeDestroy&& beforeDestroy);

  template <typename BeforeDestroy>
  size_type eraseInto(key_type const& key, BeforeDestroy&& beforeDestroy);

  mapped_type& at(key_type const& key);
  template <typename K> mapped_type& at(K const& key); // heterogeneous
  mapped_type const& at(key_type const& key) const;

  mapped_type& operator[](key_type const& key);

  mapped_type& operator[](key_type&& key);

  size_type count(key_type const& key) const;

  F14HashToken prehash(key_type const& key) const;

  iterator find(key_type const& key);
  const_iterator find(key_type const& key) const;
  iterator find(F14HashToken const& token, key_type const& key);
  const_iterator find(F14HashToken const& token, key_type const& key) const;

  bool contains(key_type const& key) const;
  bool contains(F14HashToken const& token, key_type const& key) const;

  std::pair<iterator, iterator> equal_range(key_type const& key);

  std::pair<const_iterator, const_iterator> equal_range(
      key_type const& key) const;

  void rehash(std::size_t bucketCapacity);

  void reserve(std::size_t capacity);

  std::size_t size() const;
};

template <typename Key, typename Mapped>
class F14VectorMapImpl
    : public F14BasicMap<Key, Mapped, VectorContainerIterator<std::pair<Key const, Mapped>*>,
                         VectorContainerIterator<std::pair<Key const, Mapped> const*>> {
  using Super = F14BasicMap<Key, Mapped, VectorContainerIterator<std::pair<Key const, Mapped>*>,
                            VectorContainerIterator<std::pair<Key const, Mapped> const*>>;
  using Super::Super;

 public: // vector storage declares its own erase, hiding the base's
  typename Super::iterator erase(typename Super::const_iterator pos);
  typename Super::iterator erase(typename Super::iterator pos);
  std::size_t erase(Key const& key);
};
} // namespace f14::detail

template <typename Key, typename Mapped>
struct F14ValueMap
    : public f14::detail::F14BasicMap<
          Key,
          Mapped,
          f14::detail::ValueContainerIterator<std::pair<Key const, Mapped>*>,
          f14::detail::ValueContainerIterator<
              std::pair<Key const, Mapped> const*>> {
  using f14::detail::F14BasicMap<
      Key,
      Mapped,
      f14::detail::ValueContainerIterator<std::pair<Key const, Mapped>*>,
      f14::detail::ValueContainerIterator<
          std::pair<Key const, Mapped> const*>>::F14BasicMap;

  void swap(F14ValueMap& rhs);
};

template <typename Key, typename Mapped>
struct F14VectorMap : public f14::detail::F14VectorMapImpl<Key, Mapped> {
  using f14::detail::F14VectorMapImpl<Key, Mapped>::F14VectorMapImpl;

  void swap(F14VectorMap& rhs);
};

template <typename Key, typename Mapped>
struct F14FastMap : public std::conditional<
                        sizeof(std::pair<Key const, Mapped>) < 24,
                        F14ValueMap<Key, Mapped>,
                        f14::detail::F14VectorMapImpl<Key, Mapped>>::type {
  using Super = typename std::conditional<
      sizeof(std::pair<Key const, Mapped>) < 24,
      F14ValueMap<Key, Mapped>,
      f14::detail::F14VectorMapImpl<Key, Mapped>>::type;
  using Super::Super;

  void swap(F14FastMap& rhs);
};
} // namespace folly

// sizeof(std::pair<const BigPoint, T>) >= 24.
struct BigPoint {
  std::uint64_t x, y, z;
  friend BigPoint operator+(const BigPoint& a, const BigPoint& b) {
    return {a.x + b.x, a.y + b.y, a.z + b.z};
  }
  friend bool operator==(const BigPoint& a, const BigPoint& b);
};

template <>
struct std::hash<BigPoint> {
  std::size_t operator()(const BigPoint& point) const;
};

void unordered_map_ok() {
  std::unordered_map<int, int> map = {{1, 1}, {2, 4}, {3, 9}};

  // Obtain long-lived references to keys and values.
  const auto& keyRef = map.begin()->first;
  const auto& valueRef = map.begin()->second;

  // Possible rehash, but std::unordered_map guarantees reference stability.
  map[4] = 16;
  const auto keyCopy = keyRef;
}

void folly_fastmap_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};

  // Obtain long-lived references to keys and values.
  const auto& keyRef = map.begin()->first;
  const auto& valueRef = map.begin()->second;

  // Possible rehash, references invalidated.
  map.emplace(4, 16);
  const auto keyCopy = keyRef;
}

void folly_fastmap_short_lived_ok() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};

  {
    // Use short-lived references in a limited scope.
    const auto& keyRef = map.begin()->first;
    const auto& valueRef = map.begin()->second;

    const auto keyCopy = keyRef;
    const auto valueCopy = valueRef;

    // No need to access keyRef and valueRef outside this block.
    // Short-lived references are still valid here.
  }

  // Modify the map (no potential issues with short-lived references).
  map[4] = 16;

  // Access elements using iterators (no long-lived references).
  for (const auto& pair : map) {
    const auto keyCopy = pair.first;
    const auto valueCopy = pair.second;
  }
}

void long_lived_but_unused_ref_ok() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};

  const auto& value = map.at(1);

  map.reserve(100);

  // value should be marked as invalidated here, but no error reported.
}

// We know there is no growth, so iterators/references wouldn't be invalidated.
void no_growth_ok_FP() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};

  const auto& keyRef = map.at(1);

  // We know that 1 is already a key in the map, so there won't be a rehash.
  map[1] = 1;

  const auto valueCopy = keyRef;
}

void folly_valuemap_bad() {
  folly::F14ValueMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto& valueRef = map.at(1);
  map.clear();
  const auto valueCopy = valueRef;
}

void folly_vectormap_bad() {
  folly::F14VectorMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto& valueRef = map.at(1);
  map.clear();
  const auto valueCopy = valueRef;
}

void folly_fastmap_clear_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto& valueRef = map.at(1);
  map.clear();
  const auto valueCopy = valueRef;
}

void folly_fastmap_rehash_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto& valueRef = map.at(1);
  map.rehash(13);
  const auto valueCopy = valueRef;
}

void folly_fastmap_reserve_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto& valueRef = map.at(1);
  map.reserve(13);
  const auto valueCopy = valueRef;
}

void folly_fastmap_operator_equal_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto& valueRef = map.at(1);
  map = folly::F14FastMap<int, int>();
  const auto valueCopy = valueRef;
}

void folly_fastmap_insert_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto& valueRef = map.at(1);
  map.insert({4, 16});
  const auto valueCopy = valueRef;
}

void folly_fastmap_hinted_insert_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto& valueRef = map.at(1);
  map.insert(map.cbegin(), {4, 16});
  const auto valueCopy = valueRef;
}

void use_return_insert_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto [it, inserted] = map.insert({4, 16});
  map.clear();
  const auto valueCopy = it->second;
}

void use_iterator_hinted_insert_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto it = map.insert(map.cbegin(), {4, 16});
  map.clear();
  const auto valueCopy = it->second;
}

void insert_initializer_list_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto& valueRef = map.at(1);
  map.insert({{4, 16}, {5, 25}});
  const auto valueCopy = valueRef;
}

void insert_range_bad(const std::initializer_list<std::pair<int, int>>& list) {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto& valueRef = map.at(1);
  map.insert(list.begin(), list.end());
  const auto valueCopy = valueRef;
}

void insert_range_from_map_bad(const folly::F14FastMap<int, int>& other) {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto& valueRef = map.at(1);
  map.insert(other.begin(), other.end());
  const auto valueCopy = valueRef;
}

void folly_fastmap_insert_or_assign_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto& valueRef = map.at(1);
  map.insert_or_assign(4, 16);
  const auto valueCopy = valueRef;
}

void folly_fastmap_token_insert_or_assign_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto& valueRef = map.at(1);
  map.insert_or_assign(map.prehash(4), 4, 16);
  const auto valueCopy = valueRef;
}

void folly_fastmap_hinted_insert_or_assign_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto& valueRef = map.at(1);
  map.insert_or_assign(map.cbegin(), 4, 16);
  const auto valueCopy = valueRef;
}

void use_return_insert_or_assign_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto [it, inserted] = map.insert_or_assign(4, 16);
  map.clear();
  const auto valueCopy = it->second;
}

void use_return_token_insert_or_assign_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto [it, inserted] = map.insert_or_assign(map.prehash(4), 4, 16);
  map.clear();
  const auto valueCopy = it->second;
}

void use_iterator_hinted_insert_or_assign_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto it = map.insert_or_assign(map.cbegin(), 4, 16);
  map.clear();
  const auto valueCopy = it->second;
}

void folly_fastmap_emplace_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto& valueRef = map.at(1);
  map.emplace(4, 16);
  const auto valueCopy = valueRef;
}

void folly_fastmap_try_emplace_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto& valueRef = map.at(1);
  map.try_emplace(4, 16);
  const auto valueCopy = valueRef;
}

void folly_fastmap_hinted_try_emplace_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto& valueRef = map.at(1);
  map.try_emplace(map.cbegin(), 4, 16);
  const auto valueCopy = valueRef;
}

void use_try_emplace_return_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto [it, inserted] = map.try_emplace(4, 16);
  map.clear();
  const auto valueCopy = it->second;
}

void use_hinted_try_emplace_iterator_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto it = map.try_emplace(map.cbegin(), 4, 16);
  map.clear();
  const auto valueCopy = it->second;
}

void folly_fastmap_try_emplace_token_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto& valueRef = map.at(1);
  map.try_emplace_token(map.prehash(4), 4, 16);
  const auto valueCopy = valueRef;
}

void folly_fastmap_emplace_hint_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto& valueRef = map.at(1);
  map.emplace_hint(map.cbegin(), 4, 16);
  const auto valueCopy = valueRef;
}

void use_iterator_emplace_hint_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto it = map.emplace_hint(map.cbegin(), 4, 16);
  map.clear();
  const auto valueCopy = it->second;
}

void folly_fastmap_operator_bracket_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto& valueRef = map.at(1);
  map[4] = 16;
  const auto valueCopy = valueRef;
}

void use_reference_operator_bracket_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto& valueRef = map[1];
  map[4] = 16;
  const auto valueCopy = valueRef;
}

void folly_fastmap_erase_bad_FN() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto& valueRef = map.at(1);
  map.erase(1);
  const auto valueCopy = valueRef;
}

void folly_fastmap_swap_ok() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  folly::F14FastMap<int, int> other;
  const auto& valueRef = map.at(1);
  map.swap(other); // valueRef now valid in other.
  const auto valueCopy = valueRef;
}

void folly_fastmap_swap_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  folly::F14FastMap<int, int> other;
  const auto& valueRef = map.at(1);
  map.swap(other); // valueRef now valid in other.
  other.clear(); // valueRef now invalid.
  const auto valueCopy = valueRef;
}

void folly_valuemap_find_arrow_bad() {
  folly::F14ValueMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto it = map.find(1);
  const auto& valueRef = it->second;
  map.clear();
  const auto valueCopy = valueRef;
}

void folly_valuemap_find_star_bad() {
  folly::F14ValueMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto it = map.find(1);
  const auto& keyRef = (*it).first;
  map.clear();
  const auto keyCopy = keyRef;
}

void folly_vectormap_find_arrow_bad() {
  folly::F14VectorMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto it = map.find(1);
  const auto& valueRef = it->second;
  map.clear();
  const auto valueCopy = valueRef;
}

void folly_vectormap_find_star_bad() {
  folly::F14VectorMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto it = map.find(1);
  const auto& keyRef = (*it).first;
  map.clear();
  const auto keyCopy = keyRef;
}

void folly_fastmap_find_arrow_bad() {
  // The underlying map is an F14ValueMap.
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto it = map.find(1);
  const auto& valueRef = it->second;
  map.clear();
  const auto valueCopy = valueRef;
}

void folly_fastmap_find_star_bad() {
  // The underlying map is an F14ValueMap.
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto it = map.find(1);
  const auto& keyRef = (*it).first;
  map.clear();
  const auto keyCopy = keyRef;
}

void folly_fastmap_big_find_arrow_bad(folly::F14FastMap<BigPoint, int>& map) {
  // The underlying map is an F14VectorMap.
  const auto it = map.find({0, 0, 0});
  const auto& valueRef = it->second;
  map.clear();
  const auto valueCopy = valueRef;
}

void folly_fastmap_big_find_star_bad(folly::F14FastMap<BigPoint, int>& map) {
  // The underlying map is an F14VectorMap.
  const auto it = map.find({0, 0, 0});
  const auto& keyRef = (*it).first;
  map.clear();
  const auto keyCopy = keyRef;
}

void folly_fastmap_begin_bad(folly::F14FastMap<int, int>& map) {
  auto it = map.begin();
  map.clear();
  ++it->second;
}

void folly_fastmap_cbegin_bad(folly::F14FastMap<int, int>& map) {
  const auto it = map.cbegin();
  map.clear();
  const auto keyCopy = it->first;
}

void folly_fastmap_iterator_increment_bad_FN(folly::F14FastMap<int, int>& map) {
  auto it = map.begin();
  ++it;
  const auto& valueRef = it->second;
  map.clear();
  const auto valueCopy = valueRef;
}

void iterator_copy_constructor_bad(folly::F14FastMap<int, int>& map) {
  const auto it = map.begin();
  const auto it2 = it;
  map.clear();
  const auto keyCopy = it2->first;
}

void iterator_copy_operator_equal_bad(folly::F14FastMap<int, int>& map) {
  const auto it = map.begin();
  folly::F14FastMap<int, int>::iterator it2;
  it2 = it;
  map.clear();
  const auto keyCopy = it2->first;
}

void weird_operator_bracket_bad_FN(folly::F14FastMap<int, int>& map) {
  // This is not valid, as the map may resize for the insert call prior to
  // accessing map[71] and constructing the pair.
  map.emplace(13, map[71]);
}

// https://github.com/facebook/folly/blob/1cf9ac0/folly/container/F14.md?plain=1#L293-L296
void reserve_operator_bracket_ok_FP(folly::F14FastMap<int, int>& map) {
  map.reserve(map.size() + 2);
  const auto& r1 = map[13];
  const auto& r2 = map[71];
  const auto r1Copy = r1;
}

void use_emplace_iterator_bad(folly::F14FastMap<int, int>& map) {
  const auto [it, inserted] = map.emplace(13, 71);
  map.clear();
  // Copy here is fine, iterator is invalid but we are not accessing it.
  const auto copy = it;
  const auto value = copy->second;
}

void multiple_lookups_existing_key_ok(folly::F14FastMap<int, int>& map) {
  const auto& valueRef = map.at(71);
  const auto key = 13;
  if (map.contains(key)) {
    map[key] = 17;
    map[key] = 31;
    map[key] = 71;
  }
  const auto valueCopy = valueRef;
}

void known_existing_map_key_count_ok(folly::F14FastMap<int, int>& map) {
  const auto& valueRef = map.at(71);
  const auto key = 13;
  if (map.count(key) != 0) {
    map[key] = std::max(map[key], 17);
  }
  const auto valueCopy = valueRef;
}

void known_existing_map_key_contains_ok(folly::F14FastMap<int, int>& map) {
  const auto& valueRef = map.at(71);
  const auto key = 13;
  if (map.contains(key)) {
    map[key] = std::max(map[key], 17);
  }
  const auto valueCopy = valueRef;
}

void known_existing_map_key_find_ok(folly::F14FastMap<int, int>& map) {
  const auto& valueRef = map.at(71);
  const auto key = 13;
  if (map.find(key) != map.end()) {
    map[key] = std::max(map[key], 17);
  }
  const auto valueCopy = valueRef;
}

void double_lookup_not_found_bad_FN(folly::F14FastMap<int, int>& map) {
  const auto& valueRef = map.at(71);
  const auto key = 13;
  if (!map.contains(key)) {
    map[key] = 17;
  }
  const auto valueCopy = valueRef;
}

void known_existing_map_key_literal_ok_FP(folly::F14FastMap<int, int>& map) {
  const auto& valueRef = map.at(71);
  if (map.contains(13)) {
    map[13] = std::max(map[13], 17);
  }
  const auto valueCopy = valueRef;
}

void delete_in_loop_ok(folly::F14FastMap<int, int*>& map) {
  for (auto& it : map) {
    delete it.second;
  }
}

void right_sequenced_before_left_ok(folly::F14FastMap<int, int>& map) {
  // > The assignment operator (=) and the compound assignment operators all
  // > group right-to-left. The right operand is sequenced before the left
  // > operand.
  // -- https://wg21.link/N4950, section 7.6.19 [expr.ass].
  map[13] = map[71] / 31;
}

void right_before_left_compound_ok(folly::F14FastMap<int, int>& map) {
  map[13] += map[71] / 31;
}

// This only seems to be a false negative for integral types.
void unsafe_assign_bad_FN(folly::F14FastMap<int, int>& map) {
  // The LHS evaluation can invalidate the RHS reference.
  map[13] = map[71];
}

void unsafe_operation_bad_FN(folly::F14FastMap<int, int>& map) {
  const auto result = map[13] * map[71];
}

void unsafe_assign_struct_bad(folly::F14FastMap<int, BigPoint>& map) {
  map[13] = map[71];
}

void unsafe_operation_struct_bad(folly::F14FastMap<int, BigPoint>& map) {
  const auto result = map[13] + map[71];
}

int mul(const int& a, const int& b) { return a * b; }

void unsafe_function_call_bad(folly::F14FastMap<int, int>& map) {
  const auto result = mul(map[13], map[71]);
}

void unsafe_function_call_lambda_bad(folly::F14FastMap<int, int>&& map) {
  [&]() { const auto result = mul(map[13], map[71]); };
}

void folly_fastmap_try_emplace_key_only_bad() {
  folly::F14FastMap<int, int> map = {{1, 1}, {2, 4}, {3, 9}};
  const auto& valueRef = map.at(1);
  map.try_emplace(4);
  const auto valueCopy = valueRef;
}

namespace f14_local_keyeq {
using Map = folly::F14FastMap<int, int>;

static int copy_key(int value) { return value; }
void mutate_key(int*);
void mutate_map(Map&);

int same_source_ok(Map& map, int key) {
  int& value = map[key];
  (void)map[key];
  return value;
}

int equal_values_ok(Map& map, int key, int other) {
  if (key != other)
    return 0;
  int& value = map[key];
  (void)map[other];
  return value;
}

int equal_cells_ok(Map& map) {
  int key = 7;
  int other = 7;
  int& value = map[key];
  (void)map[other];
  return value;
}

int equal_literals_ok(Map& map) {
  int& value = map[7];
  (void)map[7];
  return value;
}

int zero_literals_ok(Map& map) {
  int& value = map[0];
  (void)map[0];
  return value;
}

int returned_key_ok(Map& map, int key) {
  int& value = map[key];
  int other = copy_key(key);
  (void)map[other];
  return value;
}

int saved_key_after_write_ok(Map& map, int key) {
  int saved = key;
  int& value = map[key];
  key = 9;
  (void)map[saved];
  return value;
}

int arithmetic_key_ok(Map& map, int key) {
  int& value = map[key];
  int other = key + 0;
  (void)map[other];
  return value;
}

int bool_key_ok(folly::F14FastMap<bool, int>& map) {
  bool key = true;
  bool other = true;
  int& value = map[key];
  (void)map[other];
  return value;
}

int wide_key_ok(folly::F14FastMap<unsigned long long, int>& map) {
  unsigned long long key = 0xffffffffffffffffULL;
  unsigned long long other = 0xffffffffffffffffULL;
  int& value = map[key];
  (void)map[other];
  return value;
}

int return_to_first_key_ok(Map& map) {
  int first = 7;
  int second = 9;
  (void)map[first];
  (void)map[second];
  const int& value = map.at(second);
  (void)map[first];
  return value;
}

int other_key_bad(Map& map, int key, int other) {
  if (key == other)
    return 0;
  int& value = map[key];
  (void)map[other];
  return value;
}

int changed_key_bad(Map& map) {
  int key = 7;
  int& value = map[key];
  key = 9;
  (void)map[key];
  return value;
}

int unknown_key_bad(Map& map, int key, int other) {
  int& value = map[key];
  (void)map[other];
  return value;
}

int mutated_key_bad(Map& map) {
  int key = 7;
  int& value = map[key];
  mutate_key(&key);
  (void)map[key];
  return value;
}

int rehash_then_equal_bad(Map& map, int key) {
  int& value = map[key];
  map.rehash(100);
  int other = key;
  (void)map[other];
  return value;
}

int reserve_then_equal_bad(Map& map, int key) {
  int& value = map[key];
  map.reserve(100);
  int other = key;
  (void)map[other];
  return value;
}

int insert_then_equal_bad(Map& map, int key) {
  int& value = map[key];
  map.insert({77, 3});
  int other = key;
  (void)map[other];
  return value;
}

int clear_removes_cached_key_bad(Map& map) {
  int key = 7;
  (void)map[key];
  map.clear();
  map.insert({3, 1});
  const int& value = map.at(3);
  int other = 7;
  (void)map[other];
  return value;
}

int assignment_removes_cached_key_bad(Map& map) {
  int key = 7;
  (void)map[key];
  Map other_map = {{3, 1}};
  map = other_map;
  const int& value = map.at(3);
  int other = 7;
  (void)map[other];
  return value;
}

int swap_removes_cached_key_bad(Map& map) {
  int key = 7;
  (void)map[key];
  Map other_map = {{3, 1}};
  map.swap(other_map);
  const int& value = map.at(3);
  int other = 7;
  (void)map[other];
  return value;
}

int unknown_map_change_bad(Map& map) {
  int key = 7;
  (void)map[key];
  mutate_map(map);
  const int& value = map.at(3);
  int other = 7;
  (void)map[other];
  return value;
}

int absent_query_copy_bad(Map& map) {
  const int& value = map.at(3);
  int key = 7;
  if (!map.contains(key)) {
    int other = 7;
    (void)map[other];
  }
  return value;
}
} // namespace f14_local_keyeq


namespace f14_helpers {
using Map = folly::F14FastMap<int, int>;
using ValueMap = folly::F14ValueMap<int, int>;
using VectorMap = folly::F14VectorMap<int, int>;
template <class M>
void touch_ref(M& map, const int& key) {
  (void)map[key];
}
template <class M>
void touch_value(M& map, int key) {
  (void)map[key];
}
template <class M>
int& get_ref(M& map, const int& key) {
  return map[key];
}
template <class M>
void nested_touch(M& map, const int& key) {
  touch_ref(map, key);
}
template <class M>
void touch_twice(M& map, const int& first, const int& second) {
  touch_ref(map, first);
  touch_ref(map, second);
}
void mutate_map(Map& map);
int unknown_key();
void changed_touch(Map& map, int key) {
  ++key;
  touch_ref(map, key);
}
void clear_touch(Map& map, const int& key) {
  map.clear();
  touch_ref(map, key);
}
void rehash_touch(Map& map, const int& key) {
  map.rehash(100);
  touch_ref(map, key);
}
void reserve_touch(Map& map, const int& key) {
  map.reserve(100);
  touch_ref(map, key);
}
void insert_touch(Map& map, const int& key) {
  map.insert({key + 1, 17});
  touch_ref(map, key);
}
void assign_touch(Map& map, Map& source, const int& key) {
  map = source;
  touch_ref(map, key);
}
void swap_clear(Map& map, Map& other) {
  map.swap(other);
  other.clear();
}
int local_equal_ok(Map& map, int key) {
  int& ref = map[key];
  (void)map[key];
  return ref;
}
int helper_equal_ok(Map& map, int key) {
  int& ref = map[key];
  touch_ref(map, key);
  return ref;
}
int helper_value_ok(Map& map, int key) {
  int& ref = map[key];
  touch_value(map, key);
  return ref;
}
int helper_guard_equal_ok(Map& map, int key, int other) {
  if (key != other)
    return 0;
  int& ref = map[key];
  touch_ref(map, other);
  return ref;
}
int nested_equal_ok(Map& map, int key) {
  int& ref = map[key];
  nested_touch(map, key);
  return ref;
}
int two_equal_ok(Map& map, int key, int other) {
  if (key != other)
    return 0;
  int& ref = map[key];
  touch_twice(map, key, other);
  return ref;
}
int helper_return_ok(Map& map, int key) {
  int& ref = get_ref(map, key);
  (void)map[key];
  return ref;
}
int alias_write_ok(Map& map, int key) {
  int& first = map[key];
  first = 11;
  int& second = get_ref(map, key);
  second = 17;
  if (first != 17) {
    int* p = nullptr;
    return *p;
  }
  return first;
}
int copy_source_ok(Map& map, int key) {
  int& ref = map[key];
  Map copy(map);
  touch_ref(map, key);
  return ref;
}
int copy_target_after_lookup_ok(Map& map, int key) {
  Map copy(map);
  int& ref = copy[key];
  touch_ref(copy, key);
  return ref;
}
int move_target_after_lookup_ok(Map& map, int key) {
  Map moved(std::move(map));
  int& ref = moved[key];
  touch_ref(moved, key);
  return ref;
}
int value_equal_ok(ValueMap& map, int key) {
  int& ref = map[key];
  touch_ref(map, key);
  return ref;
}
int vector_equal_ok(VectorMap& map, int key) {
  int& ref = map[key];
  touch_ref(map, key);
  return ref;
}
int query_then_equal_ok(Map& map, int key) {
  int& ref = map[key];
  (void)map.contains(key);
  touch_ref(map, key);
  return ref;
}
int swap_only_ok(Map& map, Map& other, int key) {
  int& ref = map[key];
  map.swap(other);
  return ref;
}
int swap_contents_equal_ok(Map& map, Map& other, int key) {
  int& ref = map[key];
  map.swap(other);
  touch_ref(other, key);
  return ref;
}
int self_swap_equal_ok(Map& map, int key) {
  int& ref = map[key];
  map.swap(map);
  touch_ref(map, key);
  return ref;
}
int different_key_bad(Map& map, int key, int other) {
  if (key == other)
    return 0;
  int& ref = map[key];
  touch_ref(map, other);
  return ref;
}
int unknown_key_bad(Map& map, int key, int other) {
  int& ref = map[key];
  touch_ref(map, other);
  return ref;
}
int changed_key_bad(Map& map, int key) {
  int& ref = map[key];
  changed_touch(map, key);
  return ref;
}
int unknown_value_key_bad(Map& map, int key) {
  int& ref = map[key];
  int other = unknown_key();
  touch_ref(map, other);
  return ref;
}
int clear_bad(Map& map, int key) {
  int& ref = map[key];
  clear_touch(map, key);
  return ref;
}
int rehash_bad(Map& map, int key) {
  int& ref = map[key];
  rehash_touch(map, key);
  return ref;
}
int reserve_bad(Map& map, int key) {
  int& ref = map[key];
  reserve_touch(map, key);
  return ref;
}
int insert_bad(Map& map, int key) {
  int& ref = map[key];
  insert_touch(map, key);
  return ref;
}
int assignment_bad(Map& map, Map& other, int key) {
  int& ref = map[key];
  assign_touch(map, other, key);
  return ref;
}
int swap_then_clear_bad(Map& map, Map& other, int key) {
  int& ref = map[key];
  swap_clear(map, other);
  return ref;
}
int unknown_witness_bad(Map& map, int key) {
  const int& ref = map.at(key);
  touch_ref(map, key);
  return ref;
}
int two_different_bad(Map& map, int key, int other) {
  if (key == other)
    return 0;
  int& ref = map[key];
  touch_twice(map, key, other);
  return ref;
}
int clear_then_new_reference_bad(Map& map, int key) {
  (void)map[key];
  map.clear();
  map.insert({key + 1, 17});
  int& ref = map.at(key + 1);
  touch_ref(map, key);
  return ref;
}
int assignment_then_new_reference_bad(Map& map, Map& other, int key) {
  (void)map[key];
  map = other;
  int& ref = map.at(key + 1);
  touch_ref(map, key);
  return ref;
}
int swap_then_new_reference_bad(Map& map, Map& other, int key) {
  (void)map[key];
  map.swap(other);
  int& ref = map.at(key + 1);
  touch_ref(map, key);
  return ref;
}
int unknown_map_then_new_reference_bad(Map& map, int key) {
  (void)map[key];
  mutate_map(map);
  int& ref = map.at(key + 1);
  touch_ref(map, key);
  return ref;
}
int copy_unknown_witness_bad(Map& map, int key) {
  (void)map[key];
  Map copy(map);
  int& ref = copy.at(key);
  touch_ref(copy, key);
  return ref;
}
int move_unknown_witness_bad(Map& map, int key) {
  (void)map[key];
  Map moved(std::move(map));
  int& ref = moved.at(key);
  touch_ref(moved, key);
  return ref;
}
int erase_reference_bad(Map& map, int key) {
  int& ref = map[key];
  map.erase(key);
  return ref;
}

int moved_source_must_forget_bad(Map& map, int key) {
  (void)map[key];
  Map moved(std::move(map));
  map.insert({key + 1, 17});
  int& ref = map.at(key + 1);
  touch_ref(map, key);
  return ref;
}
int copied_source_membership_ok(Map& map, int key) {
  (void)map[key];
  Map copy(map);
  map.insert({key + 1, 17});
  int& ref = map.at(key + 1);
  touch_ref(map, key);
  return ref;
}

int legacy_clear_then_helper_bad(Map& map, int key) {
  (void)map[key];
  map.clear();
  map.insert({key + 1, 17});
  int& ref = map.at(key + 1);
  (void)map[key];
  touch_ref(map, key);
  return ref;
}
int ignored_find_then_helper_bad(Map& map, int old_key, int new_key) {
  if (old_key == new_key)
    return 0;
  int& ref = map[old_key];
  auto ignored = map.find(new_key);
  (void)map[new_key];
  touch_ref(map, new_key);
  return ref;
}
int ignored_find_repeated_then_helper_bad(Map& map, int old_key, int new_key) {
  if (old_key == new_key)
    return 0;
  int& ref = map[old_key];
  auto ignored = map.find(new_key);
  (void)map[new_key];
  (void)map[new_key];
  touch_ref(map, new_key);
  return ref;
}
} // namespace f14_helpers

namespace folly {
// Not modelled.
template <typename Key, typename Mapped>
struct F14NodeMap
    : public f14::detail::F14BasicMap<
          Key,
          Mapped,
          f14::detail::ValueContainerIterator<std::pair<Key const, Mapped>*>,
          f14::detail::ValueContainerIterator<
              std::pair<Key const, Mapped> const*>> {};
} // namespace folly

namespace f14_erase {
using Map = folly::F14FastMap<int, int>;

int erase_iterator_then_deref_bad() {
  Map m;
  m[1] = 7;
  auto it = m.begin();
  m.erase(it);
  return it->second;
}

// A key is identified by the variable holding it, unchanged in between.
int erase_key_then_reference_bad() {
  Map m;
  int key = 1;
  int& r = m[key];
  m.erase(key);
  return r;
}

int erase_key_then_found_iterator_bad() {
  Map m;
  int key = 1;
  m[key] = 7;
  auto it = m.find(key);
  m.erase(key);
  return it->second;
}

int erase_found_iterator_then_reference_bad() {
  Map m;
  int key = 1;
  m[key] = 7;
  const int& r = m.at(key);
  m.erase(m.find(key));
  return r;
}

int reference_through_iterator_then_erase_bad() {
  Map m;
  int key = 1;
  m[key] = 7;
  auto it = m.find(key);
  int& v = it->second;
  m.erase(it);
  return v;
}

int erase_same_symbolic_key_bad(int key) {
  Map m;
  int& r = m[key];
  m.erase(key);
  return r;
}

// Equal values do not prove equal keys: an integral cast of a symbolic value is
// the identity in Pulse.
int FN_erase_equal_symbolic_key_bad(int key, int other) {
  if (key != other) {
    return 0;
  }
  Map m;
  int& r = m[key];
  m.erase(other);
  return r;
}

int FN_erase_literal_key_reference_bad() {
  Map m;
  int& r = m[1];
  m.erase(1);
  return r;
}

// key names 256 and narrowed names 0, but Pulse gives them one value.
int narrowed_key_reference_ok(int key) {
  int narrowed = static_cast<unsigned char>(key);
  if (key != 256) {
    return 0;
  }
  Map m;
  m[0] = 7;
  m[256] = 31;
  const int& r = m.at(narrowed);
  m.erase(key);
  return r;
}

int null_after_narrowed_key_reference_bad(int key) {
  int narrowed = static_cast<unsigned char>(key);
  if (key != 256) {
    return 0;
  }
  Map m;
  m[0] = 7;
  m[256] = 31;
  const int& r = m.at(narrowed);
  m.erase(key);
  int got = r;
  int* p = nullptr;
  return got + *p;
}

int erase_changed_key_reference_ok(int key) {
  Map m;
  m[key] = 7;
  m[key + 1] = 8;
  int& r = m[key];
  key = key + 1;
  m.erase(key);
  return r;
}

int erase_parameter_map_iterator_bad(Map& m, int key) {
  auto it = m.find(key);
  m.erase(it);
  return it->second;
}

int erase_checked_iterator_bad(Map& m, int key) {
  auto it = m.find(key);
  if (it != m.end()) {
    m.erase(it);
    return it->second;
  }
  return 0;
}

int erase_const_iterator_bad(Map& m) {
  Map::const_iterator it = m.cbegin();
  m.erase(it);
  return it->second;
}

int erase_emplaced_iterator_bad(Map& m) {
  auto result = m.emplace(1, 7);
  m.erase(result.first);
  return result.first->second;
}

int erase_value_map_iterator_bad() {
  folly::F14ValueMap<int, int> m;
  m[1] = 7;
  auto it = m.begin();
  m.erase(it);
  return it->second;
}

int erase_vector_map_iterator_bad() {
  folly::F14VectorMap<int, int> m;
  m[1] = 7;
  auto it = m.begin();
  m.erase(it);
  return it->second;
}

int erase_vector_map_key_reference_bad() {
  folly::F14VectorMap<int, int> m;
  int key = 1;
  int& r = m[key];
  m.erase(key);
  return r;
}

// The underlying map is an F14VectorMap.
int erase_big_fast_map_iterator_bad(folly::F14FastMap<BigPoint, int>& m) {
  auto it = m.find({1, 2, 3});
  m.erase(it);
  return it->second;
}

// Later invalidations of the map are still reported after an erase.
int clear_after_erase_bad() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  m.erase(2);
  auto it = m.begin();
  m.clear();
  return it->second;
}

int erase_other_key_reference_ok() {
  Map m;
  m[1] = 7;
  const int& r = m.at(1);
  m.erase(2);
  return r;
}

int erase_other_symbolic_key_reference_ok(int key, int other) {
  if (key == other) {
    return 0;
  }
  Map m;
  int& r = m[key];
  m.erase(other);
  return r;
}

int erase_other_found_iterator_reference_ok() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  const int& r = m.at(1);
  m.erase(m.find(2));
  return r;
}

int other_iterator_after_erase_ok() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  auto a = m.find(1);
  auto b = m.find(2);
  m.erase(b);
  return a->second;
}

void erase_found(Map& m, int key) { m.erase(m.find(key)); }

int caller_iterator_after_callee_erase_ok() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  auto it = m.find(1);
  erase_found(m, 2);
  return it->second;
}

// A heterogeneous lookup goes through the map's hasher and equality, which may
// resolve the key to another stored key: its value identifies no element.
int heterogeneous_erase_other_key_ok() {
  Map m;
  m[-1] = 8;
  m[1] = 7;
  const int& r = m.at(1);
  m.erase(1L);
  return r;
}

int heterogeneous_lookup_then_erase_ok() {
  Map m;
  m[-1] = 8;
  m[1] = 7;
  const int& r = m.at(1L);
  m.erase(1);
  return r;
}

// An iterator of another map, used as a key here.
int erase_other_map_iterator_key_ok(Map& source) {
  auto key = source.find(1);
  folly::F14ValueMap<Map::iterator, int> index;
  index[key] = 3;
  index.erase(key);
  return key->second;
}

int erased_iterator_copy_bad() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  auto it = m.find(1);
  auto copy = it;
  m.erase(it);
  return copy->second;
}

// Every handout named key 1, so all are invalid.
int erase_one_of_same_key_iterators_bad() {
  Map m;
  int key = 1;
  m[key] = 7;
  auto a = m.find(key);
  auto b = m.find(key);
  m.erase(a);
  return b->second;
}

// A heterogeneous erase taking another map's iterator as its key returns a
// count: the erase of an unknown key.
int erase_foreign_iterator_key_ok(folly::F14VectorMap<int, int>& source) {
  auto it = source.find(7);
  Map m;
  m[7] = 1;
  m.erase(it);
  return it->second;
}

int erase_twice_bad() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  auto it = m.find(1);
  m.erase(it);
  m.erase(it);
  return 0;
}

// The other iterator stays valid, so the null dereference after it is reached.
int null_after_other_iterator_bad() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  auto a = m.find(1);
  auto b = m.find(2);
  m.erase(a);
  int value = b->second;
  int* p = nullptr;
  return value + *p;
}

int erase_returned_iterator_ok() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  auto it = m.erase(m.begin());
  return it == m.end() ? 0 : it->second;
}

int erase_in_loop_ok(Map& m) {
  int sum = 0;
  for (auto it = m.begin(); it != m.end();) {
    if (it->second == 0) {
      it = m.erase(it);
    } else {
      sum += it->second;
      ++it;
    }
  }
  return sum;
}

int lookup_after_erase_ok() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  m.erase(1);
  return m.at(2);
}

int copy_before_erase_ok() {
  Map m;
  m[1] = 7;
  auto it = m.begin();
  int v = it->second;
  m.erase(it);
  return v;
}

// Another handout of the erased element, when handouts were mixed.
int FN_other_handout_of_erased_element_bad() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  auto a = m.find(1);
  auto b = m.find(1);
  m.erase(a);
  return b->second;
}

// References share the field cells of the pair: they are invalidated only when
// every handout named the erased element.
int FN_reference_after_mixed_handouts_then_erase_bad() {
  Map m;
  m[1] = 7;
  m[2] = 8;
  auto it = m.find(1);
  int& v = it->second;
  m.erase(it);
  return v;
}

// What the caller handed out of the map is unknown.
int FN_parameter_map_reference_then_erase_bad(Map& m, int key) {
  const int& r = m.at(key);
  m.erase(key);
  return r;
}

// An unknown call on the map forgets what was handed out.
int FN_reference_after_unknown_call_then_erase_bad() {
  Map m;
  m[1] = 7;
  auto it = m.find(1);
  if (it == m.end()) {
    return 0;
  }
  int& v = it->second;
  m.erase(it);
  return v;
}

// Vector storage moves its last element into the erased slot.
int FN_vector_erase_moves_last_reference_bad() {
  folly::F14VectorMap<int, int> m;
  m[2] = 8;
  m[1] = 7;
  const int& r = m.at(1);
  m.erase(2);
  return r;
}

// eraseInto, range erase and F14NodeMap are not modelled.
struct BeforeDestroy {
  void operator()(int&&, int&&) const;
};

int FN_erase_into_iterator_bad() {
  Map m;
  m[1] = 7;
  auto it = m.find(1);
  m.eraseInto(it, BeforeDestroy{});
  return it->second;
}

int FN_range_erase_reference_bad() {
  Map m;
  m[1] = 7;
  const int& r = m.at(1);
  m.erase(m.cbegin(), m.cend());
  return r;
}

int FN_node_map_erase_iterator_bad() {
  folly::F14NodeMap<int, int> m;
  m[1] = 7;
  auto it = m.begin();
  m.erase(it);
  return it->second;
}
} // namespace f14_erase
