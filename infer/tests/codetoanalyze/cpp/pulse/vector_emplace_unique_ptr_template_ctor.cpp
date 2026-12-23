/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Mirrors the standard library where it matters: the vector's members are
// declared only, except swap(), which exchanges the members as the library's
// own body does, and unique_ptr's pointer constructor is a template, as in
// libc++ and libstdc++, so emplace_back(new W()) never instantiates it. Do not
// include C++ standard headers.
namespace std {
template <class T>
struct allocator {};

template <class T>
struct default_delete {
  void operator()(T* p) const { delete p; }
};

template <class T, class D = default_delete<T>>
class unique_ptr {
 public:
  template <class P>
  explicit unique_ptr(P p) : ptr_(p) {}
  unique_ptr(unique_ptr&& other) : ptr_(other.ptr_) { other.ptr_ = nullptr; }
  ~unique_ptr() {
    if (ptr_) {
      D()(ptr_);
    }
  }
  T* release() {
    T* p = ptr_;
    ptr_ = nullptr;
    return p;
  }

 private:
  T* ptr_;
};

template <class T, class A = allocator<T>>
class vector {
 public:
  vector();
  ~vector();
  template <class... Args>
  T& emplace_back(Args&&... args);
  void push_back(T&& value);
  void reserve(unsigned long n);
  T& back();
  void swap(vector& other) {
    T* b = begin_;
    T* e = end_;
    T* c = cap_;
    begin_ = other.begin_;
    end_ = other.end_;
    cap_ = other.cap_;
    other.begin_ = b;
    other.end_ = e;
    other.cap_ = c;
  }

 private:
  T* begin_;
  T* end_;
  T* cap_;
};
} // namespace std

namespace vector_emplace_unique_ptr_template_ctor {

struct W {
  int value = 0;
};

// the vector owns the object through the unique_ptr it builds
void emplace_back_raw_new_ok() {
  std::vector<std::unique_ptr<W>> pool;
  pool.emplace_back(new W());
}

void reserve_then_emplace_back_raw_new_ok() {
  std::vector<std::unique_ptr<W>> pool;
  pool.reserve(4);
  pool.emplace_back(new W());
}

void push_back_constructed_ok() {
  std::vector<std::unique_ptr<W>> pool;
  pool.push_back(std::unique_ptr<W>(new W()));
}

// a raw pointer element owns nothing
void raw_pointer_vector_bad() {
  std::vector<W*> pool;
  pool.emplace_back(new W());
}

void emplace_back_then_release_bad() {
  std::vector<std::unique_ptr<W>> pool;
  pool.emplace_back(new W());
  W* p = pool.back().release();
  (void)p;
}

// swap() exchanges the vectors' members, not the storage the models keep, so
// the elements built from raw pointers are no longer disposed of
void swap_then_release_bad() {
  std::vector<std::unique_ptr<W>> a;
  std::vector<std::unique_ptr<W>> b;
  a.emplace_back(new W());
  a.swap(b);
  W* p = b.back().release();
  (void)p;
}

// KNOWN LIMITATION: the vector that outlives the read owns the object, which
// is reported as leaked, as before the elements were modelled
int FP_swap_then_read_ok() {
  std::vector<std::unique_ptr<W>> outer;
  W* p = new W();
  {
    std::vector<std::unique_ptr<W>> inner;
    inner.emplace_back(p);
    outer.swap(inner);
  }
  return p->value;
}

} // namespace vector_emplace_unique_ptr_template_ctor
