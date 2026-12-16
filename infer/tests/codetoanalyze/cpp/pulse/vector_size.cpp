/* Copyright (c) Meta Platforms, Inc. and affiliates.
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree. */
#include <cstddef>
#include <initializer_list>
#include <memory>
#include <vector>
#include <utility>
namespace vector_size_model {
int assign_count_ok() {
  std::vector<int> v;
  v.push_back(7);
  v.assign(3, 9);
  if (v.size() != 3) {
    int* p = nullptr;
    return *p;
  }
  v.clear();
  return 0;
}
int assign_zero_ok() {
  std::vector<int> v;
  v.push_back(7);
  v.assign(0, 9);
  if (v.size() != 0) {
    int* p = nullptr;
    return *p;
  }
  v.clear();
  return 0;
}
int copy_assign_ok() {
  std::vector<int> a, b;
  a.push_back(7);
  b.push_back(1);
  b.push_back(2);
  a = b;
  if (a.size() != 2) {
    int* p = nullptr;
    return *p;
  }
  a.clear();
  return 0;
}
int copy_assign_empty_ok() {
  std::vector<int> a, b;
  a.push_back(7);
  a = b;
  if (a.size() != 0) {
    int* p = nullptr;
    return *p;
  }
  a.clear();
  return 0;
}
int copy_assign_size_bad() {
  std::vector<int> a, b;
  a.push_back(7);
  b.push_back(1);
  b.push_back(2);
  a = b;
  if (a.size() == 2) {
    int* p = nullptr;
    return *p;
  }
  a.clear();
  return 0;
}
int move_assign_ok() {
  std::vector<int> a, b;
  a.push_back(7);
  b.push_back(1);
  b.push_back(2);
  a = std::move(b);
  if (a.size() != 2 || b.size() != 0) {
    int* p = nullptr;
    return *p;
  }
  a.clear();
  b.clear();
  return 0;
}
int assign_list_ok() {
  std::vector<int> v;
  v.push_back(7);
  v.assign({1, 2});
  if (v.size() != 2) {
    int* p = nullptr;
    return *p;
  }
  v.clear();
  return 0;
}
int assign_list_operator_ok() {
  std::vector<int> v;
  v.push_back(7);
  v = {1, 2, 3};
  if (v.size() != 3) {
    int* p = nullptr;
    return *p;
  }
  v.clear();
  return 0;
}
// Existing conservative range-size gap.
int FP_assign_range_ok() {
  std::vector<int> v, src;
  src.push_back(1);
  src.push_back(2);
  v.assign(src.begin(), src.end());
  if (v.size() != 2) {
    int* p = nullptr;
    return *p;
  }
  v.clear();
  return 0;
}
int erase_one_ok() {
  std::vector<int> v;
  v.push_back(1);
  v.push_back(2);
  v.push_back(3);
  v.erase(v.begin());
  if (v.size() != 2) {
    int* p = nullptr;
    return *p;
  }
  v.clear();
  return 0;
}
// Existing conservative range-size gap.
int FP_erase_all_ok() {
  std::vector<int> v;
  v.push_back(1);
  v.push_back(2);
  v.erase(v.begin(), v.end());
  if (v.size() != 0) {
    int* p = nullptr;
    return *p;
  }
  v.clear();
  return 0;
}
// Existing conservative range-size gap.
int FP_erase_empty_range_ok() {
  std::vector<int> v;
  v.push_back(1);
  v.erase(v.begin(), v.begin());
  if (v.size() != 1) {
    int* p = nullptr;
    return *p;
  }
  v.clear();
  return 0;
}
int insert_one_ok() {
  std::vector<int> v;
  v.push_back(1);
  v.insert(v.end(), 2);
  if (v.size() != 2) {
    int* p = nullptr;
    return *p;
  }
  v.clear();
  return 0;
}
int insert_count_ok() {
  std::vector<int> v;
  v.push_back(1);
  v.insert(v.end(), 3, 2);
  if (v.size() != 4) {
    int* p = nullptr;
    return *p;
  }
  v.clear();
  return 0;
}
int insert_zero_ok() {
  std::vector<int> v;
  v.push_back(1);
  v.insert(v.end(), 0, 2);
  if (v.size() != 1) {
    int* p = nullptr;
    return *p;
  }
  v.clear();
  return 0;
}
int insert_list_ok() {
  std::vector<int> v;
  v.push_back(1);
  v.insert(v.end(), {2, 3});
  if (v.size() != 3) {
    int* p = nullptr;
    return *p;
  }
  v.clear();
  return 0;
}
// Existing conservative range-size gap.
int FP_insert_range_ok() {
  std::vector<int> v, src;
  v.push_back(1);
  src.push_back(2);
  src.push_back(3);
  v.insert(v.end(), src.begin(), src.end());
  if (v.size() != 3) {
    int* p = nullptr;
    return *p;
  }
  v.clear();
  return 0;
}
int resize_grow_ok() {
  std::vector<int> v;
  v.push_back(1);
  v.resize(3);
  if (v.size() != 3) {
    int* p = nullptr;
    return *p;
  }
  v.clear();
  return 0;
}
int resize_shrink_ok() {
  std::vector<int> v;
  v.push_back(1);
  v.push_back(2);
  v.resize(1);
  if (v.size() != 1) {
    int* p = nullptr;
    return *p;
  }
  v.clear();
  return 0;
}
int resize_zero_ok() {
  std::vector<int> v;
  v.push_back(1);
  v.resize(0);
  if (v.size() != 0) {
    int* p = nullptr;
    return *p;
  }
  v.clear();
  return 0;
}
int resized_size_bad() {
  std::vector<int> v;
  v.resize(3);
  if (v.size() == 3) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}
int copy_assignment_invalidates_bad() {
  std::vector<int> a, b;
  a.push_back(7);
  int* p = &a[0];
  a = b;
  a.clear();
  return *p;
}
int copy_assignment_keeps_source_ok() {
  std::vector<int> a, b;
  b.push_back(7);
  int* p = &b[0];
  a = b;
  a.clear();
  return *p;
}

int copy_untrusted_source_zero_guard_ok() {
  std::vector<int> v;
  v.push_back(7);
  std::vector<int> src{1, 2};
  v = src;
  if (v.size() == 0) {
    int* p = nullptr;
    return *p;
  }
  v.clear();
  return 0;
}
int insert_untrusted_receiver_size_bad() {
  std::vector<int> v{1, 2};
  v.insert(v.end(), 1, 3);
  if (v.size() == 3) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}
int insert_computed_count_size_bad() {
  std::vector<int> v;
  v.push_back(1);
  std::vector<int> other{2, 3};
  v.insert(v.end(), other.size(), 7);
  if (v.size() == 3) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// Copy assignment gives the destination the size of the source, whatever is known about the
// source's capacity: a copy of a vector, a parameter, an assignment made in a callee.
int copy_assign_from_copy_size_bad() {
  std::vector<int> b;
  b.push_back(1);
  std::vector<int> c = b;
  b.clear();
  std::vector<int> a;
  a = c;
  c.clear();
  if (!a.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}
int copy_assign_from_empty_copy_ok() {
  std::vector<int> a, b;
  a.push_back(7);
  std::vector<int> c = b;
  b.push_back(1);
  a = c;
  c.push_back(2);
  if (!a.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}
int copy_assign_from_parameter_size_bad(const std::vector<int>& src) {
  std::vector<int> a;
  a = src;
  if (!a.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}
int copy_assign_from_empty_parameter_ok(const std::vector<int>& src) {
  if (!src.empty()) {
    return 0;
  }
  std::vector<int> a;
  a.push_back(7);
  a = src;
  if (!a.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}
void assign_vector(std::vector<int>& dst, const std::vector<int>& src) { dst = src; }
int copy_assign_in_callee_size_bad() {
  std::vector<int> a, b;
  b.push_back(1);
  assign_vector(a, b);
  if (!a.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}
int copy_assign_in_callee_empty_ok() {
  std::vector<int> a, b;
  a.push_back(7);
  assign_vector(a, b);
  if (!a.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}
int copy_assign_from_reserved_source_bad() {
  std::vector<int> a, b;
  b.reserve(2);
  b.push_back(1);
  a = b;
  if (!a.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// Where the source's size is not established -- a list of unknown length, a range that is not
// measured, a vector built by a constructor without a model -- the destination gets the size it
// had before this tracking: its own, unless the source's capacity is known.
std::initializer_list<int> get_list();

int copy_after_unknown_list_bad() {
  std::vector<int> src(get_list());
  std::vector<int> dst;
  dst.push_back(1);
  dst = src;
  src.clear();
  if (!dst.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// The same in both orders: a size established by a first copy is not kept as a fact when the
// second copy's source is not measured.
int copy_then_unmeasured_nonempty_bad() {
  std::vector<int> dst{1};
  std::vector<int> empty;
  std::vector<int> same(empty);
  dst = same;
  int data[] = {1};
  same.assign(data, data + 1);
  dst = same;
  if (!dst.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int copy_then_unmeasured_empty_ok() {
  std::vector<int> dst;
  std::vector<int> one{1};
  std::vector<int> src(one);
  dst = src;
  int data[] = {1};
  std::vector<int> empty(data, data);
  dst = empty;
  if (!dst.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// a copy of a vector whose size is not established has no established size either
int copy_of_unmeasured_range_ok() {
  int data[] = {1};
  std::vector<int> range(data, data);
  std::vector<int> src(range);
  std::vector<int> dst;
  dst = src;
  if (!dst.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int copy_from_stale_zero_bad() {
  int data[] = {1};
  std::vector<int> nonempty(data, data + 1);
  std::vector<int> stale;
  stale = nonempty;
  std::vector<int> dst{1};
  dst = stale;
  if (!dst.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int copy_from_stale_one_ok() {
  int data[] = {1};
  std::vector<int> empty(data, data);
  std::vector<int> stale{1};
  stale = empty;
  std::vector<int> dst;
  dst = stale;
  if (!dst.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// a size that is not established tells nothing about the positions of the vector
int range_from_stale_extent_bad() {
  int data[] = {1};
  std::vector<int> nonempty(data, data + 1);
  std::vector<int> stale;
  stale = nonempty;
  std::vector<int> dst;
  dst.assign(stale.begin(), stale.end());
  if (!dst.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// FP: the range constructor has no model, so the size of [stale] is not established
int FP_empty_range_from_stale_extent_ok() {
  int data[] = {1};
  std::vector<int> empty(data, data);
  std::vector<int> stale{1};
  stale = empty;
  std::vector<int> dst;
  dst.assign(stale.begin(), stale.end());
  if (!dst.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int copy_after_empty_range_construction_ok() {
  int data[] = {1};
  std::vector<int> src(data, data);
  std::vector<int> dst;
  dst = src;
  src.clear();
  if (!dst.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// A range that is provably empty gives size 0, which the destination takes.
int copy_after_empty_range_assign_ok() {
  std::vector<int> src;
  std::vector<int> empty;
  src.assign(empty.begin(), empty.end());
  std::vector<int> dst{2};
  dst = src;
  src.clear();
  if (!dst.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int copy_after_identical_range_assign_ok() {
  std::vector<int> src;
  std::vector<int> vals{7};
  auto first = vals.begin();
  src.assign(first, first);
  std::vector<int> dst{2};
  dst = src;
  src.clear();
  if (!dst.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int copy_after_offset_empty_range_ok() {
  std::vector<int> range{1};
  auto first = range.begin() + 1;
  auto last = range.end();
  std::vector<int> src;
  src.assign(first, last);
  std::vector<int> dst{2};
  dst = src;
  src.clear();
  if (!dst.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int copy_after_offset_nonempty_range_bad() {
  std::vector<int> range{1, 2};
  auto first = range.begin();
  auto last = first;
  ++last;
  std::vector<int> src;
  src.assign(first, last);
  std::vector<int> dst{1};
  dst = src;
  src.clear();
  if (!dst.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// a move with std::allocator takes the storage and empties the source
int copy_after_move_with_std_allocator_ok() {
  std::vector<int> src{7};
  std::vector<int> moved(std::move(src), std::allocator<int>());
  std::vector<int> dst{2};
  dst = src;
  src.clear();
  if (!dst.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// With another allocator a move may keep the source's elements, depending on allocator equality
// and propagation, which is not modelled: such a vector keeps the simpler model, where every move
// empties the source and a copy assignment keeps the destination's size unless the source's
// capacity is known.
template <class T>
struct IdAllocator {
  using value_type = T;
  int id;
  explicit IdAllocator(int id) noexcept : id(id) {}
  template <class U>
  IdAllocator(const IdAllocator<U>& other) noexcept : id(other.id) {}
  T* allocate(std::size_t n) { return std::allocator<T>().allocate(n); }
  void deallocate(T* p, std::size_t n) { std::allocator<T>().deallocate(p, n); }
};
template <class T, class U>
bool operator==(const IdAllocator<T>& a, const IdAllocator<U>& b) noexcept {
  return a.id == b.id;
}
template <class T, class U>
bool operator!=(const IdAllocator<T>& a, const IdAllocator<U>& b) noexcept {
  return !(a == b);
}

int copy_after_move_to_other_allocator_bad() {
  using V = std::vector<int, IdAllocator<int>>;
  V src({7}, IdAllocator<int>(1));
  V moved(std::move(src), IdAllocator<int>(2));
  V dst({2}, IdAllocator<int>(1));
  dst = src;
  src.clear();
  if (!dst.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int copy_after_move_assignment_to_other_allocator_bad() {
  using V = std::vector<int, IdAllocator<int>>;
  V src({7}, IdAllocator<int>(1));
  V moved({8}, IdAllocator<int>(2));
  moved = std::move(src);
  V dst({2}, IdAllocator<int>(1));
  dst = src;
  src.clear();
  if (!dst.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// FP: the moved-from source is empty, but the destination keeps its size
int FP_copy_after_move_keeping_allocator_ok() {
  using V = std::vector<int, IdAllocator<int>>;
  V src({7}, IdAllocator<int>(1));
  V moved(std::move(src));
  V dst({2}, IdAllocator<int>(1));
  dst = src;
  src.clear();
  if (!dst.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

template <class T>
struct DefaultIdAllocator {
  using value_type = T;
  int id;
  explicit DefaultIdAllocator(int id = 7) : id(id) {}
  template <class U>
  DefaultIdAllocator(const DefaultIdAllocator<U>& other) : id(other.id) {}
  T* allocate(std::size_t n) { return std::allocator<T>{}.allocate(n); }
  void deallocate(T* p, std::size_t n) { std::allocator<T>{}.deallocate(p, n); }
  template <class U>
  bool operator==(const DefaultIdAllocator<U>& other) const {
    return id == other.id;
  }
  template <class U>
  bool operator!=(const DefaultIdAllocator<U>& other) const {
    return !(*this == other);
  }
};

int copy_after_move_to_equal_allocator_ok() {
  using V = std::vector<int, DefaultIdAllocator<int>>;
  V src({1}, DefaultIdAllocator<int>(7));
  V moved(std::move(src), DefaultIdAllocator<int>(7));
  V dst;
  dst = src;
  src.clear();
  if (!dst.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int copy_after_move_assignment_to_equal_allocator_ok() {
  using V = std::vector<int, DefaultIdAllocator<int>>;
  V src({1}, DefaultIdAllocator<int>(7));
  V moved(DefaultIdAllocator<int>(7));
  moved = std::move(src);
  V dst;
  dst = src;
  src.clear();
  if (!dst.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// equal stateful allocators: the move takes the storage and the source is empty
int move_to_equal_stateful_allocator_source_ok() {
  using V = std::vector<int, DefaultIdAllocator<int>>;
  V src({1}, DefaultIdAllocator<int>(7));
  V moved(std::move(src), DefaultIdAllocator<int>(7));
  if (!src.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int move_assignment_to_equal_stateful_allocator_source_ok() {
  using V = std::vector<int, DefaultIdAllocator<int>>;
  V src({1}, DefaultIdAllocator<int>(7));
  V moved(DefaultIdAllocator<int>(7));
  moved = std::move(src);
  if (!src.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// FN: unequal allocators move the elements one by one and the source keeps them, but every move
// empties the source in the model
int FN_move_to_unequal_stateful_allocator_source_bad() {
  using V = std::vector<int, DefaultIdAllocator<int>>;
  V src({1}, DefaultIdAllocator<int>(1));
  V moved(std::move(src), DefaultIdAllocator<int>(2));
  if (!src.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

template <class T>
struct StatelessAllocator {
  using value_type = T;
  StatelessAllocator() = default;
  template <class U>
  StatelessAllocator(const StatelessAllocator<U>&) {}
  T* allocate(std::size_t n) { return std::allocator<T>{}.allocate(n); }
  void deallocate(T* p, std::size_t n) { std::allocator<T>{}.deallocate(p, n); }
};
template <class T, class U>
bool operator==(const StatelessAllocator<T>&, const StatelessAllocator<U>&) {
  return true;
}
template <class T, class U>
bool operator!=(const StatelessAllocator<T>&, const StatelessAllocator<U>&) {
  return false;
}

// FP: the moved-from source is empty, but the destination keeps its size
int FP_copy_after_move_with_stateless_allocator_ok() {
  using V = std::vector<int, StatelessAllocator<int>>;
  V src{7};
  V moved(std::move(src), StatelessAllocator<int>());
  V dst{2};
  dst = src;
  src.clear();
  if (!dst.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

// a range of such a vector is not measured: the destination keeps its size, here 0
int copy_after_custom_allocator_empty_range_ok() {
  std::vector<int, DefaultIdAllocator<int>> range;
  std::vector<int> src;
  src.assign(range.begin(), range.end());
  std::vector<int> dst;
  dst = src;
  src.clear();
  if (!dst.empty()) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}
} // namespace vector_size_model
