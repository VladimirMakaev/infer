/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <cstddef>
#include <new>

// The shape of the Guidelines Support Library's span: a pointer and an extent,
// and a defaulted destructor. That destructor is trivial, so clang never
// defines it and every span going out of scope calls a procedure with no body.
namespace gsl {
constexpr std::size_t dynamic_extent = static_cast<std::size_t>(-1);

template <class ElementType, std::size_t Extent = dynamic_extent>
class span {
 public:
  using pointer = ElementType*;
  using size_type = std::size_t;
  span() noexcept : data_(nullptr), size_(0) {}
  span(pointer ptr, size_type count) noexcept : data_(ptr), size_(count) {}
  template <std::size_t N>
  span(ElementType (&arr)[N]) noexcept : data_(arr), size_(N) {}
  span(const span& other) noexcept = default;
  ~span() noexcept = default;
  span& operator=(const span& other) noexcept = default;
  size_type size() const noexcept { return size_; }
  pointer data() const noexcept { return data_; }
  ElementType& operator[](size_type idx) const noexcept { return data_[idx]; }

 private:
  pointer data_;
  size_type size_;
};
} // namespace gsl

// a class with the same name in another namespace, whose destructor does
// release what it holds
namespace gsl_span_lookalike {
template <class T>
class span {
 public:
  explicit span(T* p) : p_(p) {}
  ~span() { delete[] p_; }

 private:
  T* p_;
};
} // namespace gsl_span_lookalike

// a gsl::span destructor that has a body is analysed, not skipped
struct OwningTag {};
struct IncrementTag {};
struct EmptyTag {};
namespace gsl {
template <>
class span<OwningTag> {
 public:
  explicit span(int* p) : p_(p) {}
  ~span() { delete p_; }

 private:
  int* p_;
};

template <>
class span<IncrementTag> {
 public:
  explicit span(int* p) : p_(p) {}
  ~span() { *p_ += 1; }

 private:
  int* p_;
};

template <>
class span<EmptyTag> {
 public:
  explicit span(int* p) : p_(p) {}
  ~span() {}

 private:
  int* p_;
};
} // namespace gsl

namespace gsl_span_destructor {

// destroying a view leaves the sequence it views alone
int stack_backing_kept_after_view_destroyed_ok() {
  int a[2] = {1, 2};
  {
    gsl::span<int> s(a);
    s[1] = 3;
  }
  if (a[0] != 1) {
    int* q = nullptr;
    return *q;
  }
  return a[1];
}

int heap_backing_kept_after_view_destroyed_ok() {
  int* p = new int[2];
  p[0] = 1;
  p[1] = 2;
  {
    gsl::span<int> s(p, 2);
    s[1] = 3;
  }
  if (p[0] != 1) {
    int* q = nullptr;
    *q = 0;
  }
  int r = p[1];
  delete[] p;
  return r;
}

// a view does not own the array, so it is still leaked
void heap_backing_leaked_after_view_destroyed_bad() {
  int* p = new int[2];
  {
    gsl::span<int> s(p, 2);
    s[0] = 1;
  }
}

int sibling_view_kept_after_copy_destroyed_ok() {
  int a[2] = {1, 2};
  gsl::span<int> outer(a);
  {
    gsl::span<int> inner = outer;
    inner[1] = 3;
  }
  if (outer.data() != a) {
    int* q = nullptr;
    return *q;
  }
  return outer[0];
}

int empty_view_destroyed_ok() {
  {
    gsl::span<int> s;
  }
  {
    gsl::span<int> t(nullptr, 0);
  }
  return 0;
}

// the destructor claims nothing about what the view pointed to
int null_backing_stays_null_after_view_destroyed_bad() {
  int* q = nullptr;
  {
    gsl::span<int> s(q, 0);
  }
  return *q;
}

int heap_backing_deleted_while_view_used_bad() {
  int* p = new int[2];
  p[0] = 1;
  gsl::span<int> s(p, 2);
  delete[] p;
  return s[0];
}

int backing_deleted_after_copy_destroyed_bad() {
  int* p = new int[2];
  p[0] = 1;
  gsl::span<int> outer(p, 2);
  {
    gsl::span<int> inner = outer;
    inner[1] = 2;
  }
  delete[] p;
  return outer[0];
}

// an explicit destructor call still ends the lifetime of the view itself
std::size_t explicitly_destroyed_view_used_bad() {
  int a[2] = {1, 2};
  gsl::span<int> s(a);
  s.~span();
  return s.size();
}

std::size_t explicitly_destroyed_view_reconstructed_ok() {
  int a[2] = {1, 2};
  gsl::span<int> s(a);
  s.~span();
  ::new (&s) gsl::span<int>(a);
  return s.size();
}

int owning_lookalike_frees_backing_bad() {
  int* p = new int[2];
  p[0] = 1;
  {
    gsl_span_lookalike::span<int> s(p);
  }
  return p[0];
}

int destructor_with_body_reads_uninitialized_bad() {
  int n;
  {
    gsl::span<IncrementTag> s(&n);
  }
  return n;
}

int empty_destructor_with_body_leaves_uninitialized_bad() {
  int n;
  {
    gsl::span<EmptyTag> s(&n);
  }
  return n;
}

int destructor_with_body_runs_bad() {
  int* p = new int(1);
  {
    gsl::span<OwningTag> s(p);
  }
  return *p;
}

} // namespace gsl_span_destructor
