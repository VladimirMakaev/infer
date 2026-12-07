/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include <stdlib.h>

namespace trivial_destructor {

// A non-owning view whose destructor is trivial although user-declared, so clang never defines
// it. Destroying the view ends its own lifetime and must not change what it points to.
template <class T>
struct View {
  T* data_;
  explicit View(T* data) : data_(data) {}
  View(const View&) = default;
  View& operator=(const View&) = default;
  ~View() = default;
  T& operator[](int i) const { return data_[i]; }
};

int backing_survives_view_ok() {
  int x = 1;
  int* slots[1] = {&x};
  {
    View<int*> v(slots);
    v[0] = &x;
  }
  int* s = slots[0];
  int missing = 0;
  if (s == nullptr) {
    missing = 1;
  }
  return *s + missing;
}

int read_first(View<int*> v) { return *v[0]; }

int backing_survives_view_argument_ok() {
  int x = 1;
  int* slots[1] = {&x};
  int r = read_first(View<int*>(slots));
  int* s = slots[0];
  int missing = 0;
  if (s == nullptr) {
    missing = 1;
  }
  return r + *s + missing;
}

int null_backing_after_view_bad() {
  int* slots[1] = {nullptr};
  { View<int*> v(slots); }
  return *slots[0];
}

void leak_backing_after_view_bad() {
  int* p = (int*)malloc(sizeof(int));
  if (p == nullptr) {
    return;
  }
  View<int> v(p);
  v[0] = 1;
}

int uninitialized_backing_after_view_bad() {
  int* p;
  { View<int*> v(&p); }
  return *p;
}

int view_keeps_backing_ok() {
  int* p = new int(1);
  { View<int> v(p); }
  int r = *p;
  delete p;
  return r;
}

// Copying an indeterminate unsigned char is allowed and only a later use of it is not, but Pulse
// reports any read of one. A view that may reach such storage keeps its destructor undefined, so
// these behave as before.

int indeterminate_unsigned_char_copy_ok() {
  unsigned char source;
  { View<unsigned char> v(&source); }
  unsigned char dest = source;
  dest = 42;
  return dest;
}

int indeterminate_unsigned_char_assign_ok() {
  unsigned char source;
  unsigned char dest;
  { View<unsigned char> v(&source); }
  dest = source;
  dest = 42;
  return dest;
}

// the call to the undefined destructor havocs [source]
int FN_indeterminate_unsigned_char_used_bad() {
  unsigned char source;
  { View<unsigned char> v(&source); }
  unsigned char dest = source;
  return dest;
}

int indeterminate_unsigned_char_copy_then_null_bad() {
  unsigned char source;
  { View<unsigned char> v(&source); }
  unsigned char dest = source;
  dest = 42;
  int* p = nullptr;
  return *p + dest;
}

int use_after_delete_through_view_bad() {
  int* p = new int(1);
  View<int> v(p);
  delete p;
  return v[0];
}

// The view itself is still gone once destroyed.

int use_view_after_its_scope_bad() {
  int x = 1;
  View<int>* pv;
  {
    View<int> v(&x);
    pv = &v;
  }
  return (*pv)[0];
}

int use_view_after_explicit_destructor_bad() {
  int x = 1;
  View<int> v(&x);
  v.~View();
  return v[0];
}

// Destructors that are not trivial keep their effects.

struct Owner {
  int* p_;
  explicit Owner(int* p) : p_(p) {}
  ~Owner() { delete p_; }
};

int owner_destructor_deletes_bad() {
  int* p = new int(1);
  { Owner o(p); }
  return *p;
}

struct ClearSlot {
  int** slot_;
  ~ClearSlot() { *slot_ = nullptr; }
};

template <class T>
struct ViewAndClear {
  View<T> view_;
  ClearSlot clear_;
  // defaulted but not trivial: it runs ~ClearSlot
  ~ViewAndClear() = default;
};

int defaulted_non_trivial_destructor_runs_bad() {
  int x = 1;
  int* slot = &x;
  { ViewAndClear<int> w{View<int>(&x), ClearSlot{&slot}}; }
  return *slot;
}

struct OutOfLineView {
  int* data_;
  // not trivial here even if it is defined as [= default] in another file
  ~OutOfLineView();
};

void out_of_line_destructor_may_free_ok() {
  int* p = (int*)malloc(sizeof(int));
  if (p == nullptr) {
    return;
  }
  OutOfLineView v{p};
}

// Value-initialization zeroes an object whose default constructor is trivial.

template <class T>
struct Pod {
  T value;
  Pod() = default;
  ~Pod() = default;
};

int value_initialized_field_bad() {
  Pod<int*> d{};
  return *d.value;
}

} // namespace trivial_destructor
