/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Mirrors how libc++ declares std::array, std::data and std::span. Do not
// include C++ standard headers.
namespace std {

using size_t = decltype(sizeof(0));

template <class T, size_t N>
struct array {
  T __elems_[N];
  T* data() noexcept;
  const T* data() const noexcept;
  T& front();
  const T& front() const;
  T& back();
  const T& back() const;
};

template <class C>
constexpr auto data(C& c) -> decltype(c.data());

template <class C>
constexpr auto data(const C& c) -> decltype(c.data());

inline constexpr size_t dynamic_extent = static_cast<size_t>(-1);

template <class T, size_t Extent = dynamic_extent>
class span {
 public:
  template <size_t N>
  span(array<T, N>& arr) noexcept;
  template <class U, size_t N>
  span(const array<U, N>& arr) noexcept;
  T* data() const noexcept;
  T& operator[](size_t idx) const;

 private:
  T* data_;
};

} // namespace std

namespace std_array_data {

int storage[64];

// null only when asked for no element, like an allocator
int* buffer_of(std::size_t n) { return n == 0 ? nullptr : storage; }

std::size_t product(const std::array<std::size_t, 2>& dims) {
  return std::data(dims)[0] * std::data(dims)[1];
}

void through_callee_ok() {
  std::array<std::size_t, 2> dims{2, 3};
  int* p = buffer_of(product(dims));
  *p = 0;
}

void through_callee_bad() {
  std::array<std::size_t, 2> dims{2, 0};
  int* p = buffer_of(product(dims));
  *p = 0;
}

void deref_write_bad() {
  std::array<int, 1> a{7};
  *std::data(a) = 0;
  if (std::data(a)[0] == 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void cached_pointer_deref_write_bad() {
  std::array<int, 1> a{7};
  int* first = std::data(a);
  *first = 0;
  if (first[0] == 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void last_element_ok() {
  std::array<int, 2> a{7, 8};
  if (a.back() != 8) {
    int* p = nullptr;
    *p = 1;
  }
}

void last_element_bad() {
  std::array<int, 2> a{7, 8};
  if (a.back() == 8) {
    int* p = nullptr;
    *p = 1;
  }
}

void const_member_alias_bad() {
  std::array<int, 2> a{7, 8};
  const auto& view = a;
  const int* alias = view.data();
  const_cast<int*>(alias)[0] = 0;
  if (std::data(view)[0] == 0) {
    int* p = nullptr;
    *p = 1;
  }
}

struct MutableCell {
  mutable int value;
};

void const_front_mutable_bad() {
  const std::array<MutableCell, 1> a{{{7}}};
  const auto* alias = &a.front();
  alias->value = 0;
  if (std::data(a)[0].value == 0) {
    int* p = nullptr;
    *p = 1;
  }
}

struct Aligned {
  int value;
};

void struct_elements_ok() {
  std::array<Aligned, 2> a{{{1}, {2}}};
  if (std::data(a)[1].value != 2) {
    int* p = nullptr;
    *p = 1;
  }
}

void c_array_elements_ok() {
  std::array<int[2], 2> a{{{1, 2}, {3, 4}}};
  if (std::data(a)[1][0] != 3) {
    int* p = nullptr;
    *p = 1;
  }
}

void nested_ok() {
  std::array<std::array<int, 2>, 2> a{{{1, 2}, {3, 4}}};
  if (std::data(*std::data(a))[1] != 2 || std::data(std::data(a)[1])[0] != 3) {
    int* p = nullptr;
    *p = 1;
  }
}

void nested_pointer_write_bad() {
  std::array<std::array<int, 2>, 2> a{{{1, 2}, {3, 4}}};
  std::data(*std::data(a))[1] = 0;
  if (std::data(std::data(a)[0])[1] == 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void span_shares_elements_ok() {
  std::array<int, 1> a{7};
  std::span<int, 1> s(a);
  s[0] = 0;
  if (std::data(a)[0] != 0) {
    int* p = nullptr;
    *p = 1;
  }
}

void span_data_write_bad() {
  std::array<int, 1> a{7};
  std::span<int, 1> s(a);
  *s.data() = 0;
  if (std::data(a)[0] == 0) {
    int* p = nullptr;
    *p = 1;
  }
}

bool span_write_survives_const_call() {
  std::array<int, 1> a{7};
  const auto& c = a;
  std::span<int, 1> s(a);
  (void)c.data();
  s[0] = 0;
  return std::data(c)[0] == 0;
}

void span_write_survives_const_call_bad() {
  if (span_write_survives_const_call()) {
    int* p = nullptr;
    *p = 1;
  }
}

extern void fill(std::array<int, 1>& a);

// the span looks the elements up at each access, after [fill] too
void spans_across_unknown_call_ok() {
  std::array<int, 1> a{7};
  std::span<int, 1> before(a);
  fill(a);
  std::span<int, 1> after(a);
  if (before.data() != after.data()) {
    int* p = nullptr;
    *p = 1;
  }
}

void unknown_call_writes_elements_bad() {
  std::array<int, 1> a{7};
  fill(a);
  if (std::data(a)[0] != 7) {
    int* p = nullptr;
    *p = 1;
  }
}

struct Holder {
  int* p;
};

extern void log_holder(const Holder& h);

// unknown calls do not write through const references
void const_logged_null_member_bad() {
  Holder h{nullptr};
  log_holder(h);
  *h.p = 1;
}

void const_logged_deleted_member_bad() {
  Holder h{new int(1)};
  delete h.p;
  log_holder(h);
  *h.p = 2;
}

// the elements are not written before the span is made: the span and
// std::data share element 0, whichever of them writes it first
int span_store_then_data_store_ok() {
  int x = 1;
  std::array<int*, 1> a;
  std::span<int*, 1> s(a);
  s[0] = nullptr;
  *std::data(a) = &x;
  return *s[0];
}

int span_store_then_data_store_null_bad() {
  int x = 1;
  std::array<int*, 1> a;
  std::span<int*, 1> s(a);
  s[0] = &x;
  *std::data(a) = nullptr;
  return *s[0];
}

int data_store_then_span_store_ok() {
  int x = 1;
  std::array<int*, 1> a;
  std::span<int*, 1> s(a);
  *std::data(a) = nullptr;
  s[0] = &x;
  return **std::data(a);
}

int data_store_then_span_store_null_bad() {
  int x = 1;
  std::array<int*, 1> a;
  std::span<int*, 1> s(a);
  *std::data(a) = &x;
  s[0] = nullptr;
  return **std::data(a);
}

} // namespace std_array_data
