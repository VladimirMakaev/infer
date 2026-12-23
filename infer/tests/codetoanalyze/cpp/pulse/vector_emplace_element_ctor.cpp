/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstddef>
#include <memory>
#include <new>
#include <utility>
#include <vector>

namespace vector_emplace_element_ctor {

struct T {
  int x;
  T() : x(0) {}
  explicit T(int v) : x(v) {}
};

// An element of class type has to be CONSTRUCTED from the emplace arguments.
// The model used to store the argument as if it were already the element, and
// for a class element `read_pushed_value` ties nothing at all, so whatever the
// argument owned was left with no owner and read as a leak. Now the element's
// real constructor runs when it is captured; a unique_ptr built from a raw
// pointer, whose constructor libc++ never exposes to the frontend, gets the
// unique_ptr model; any other element that cannot be constructed at least
// keeps the argument reachable from the vector, which is what an unmodelled
// container already gets.
void emplace_back_new_ok(std::vector<std::unique_ptr<T>>& v) {
  v.emplace_back(new T(1));
}

void emplace_back_raw_local_ok(std::vector<std::unique_ptr<T>>& v) {
  T* p = new T(2);
  v.emplace_back(p);
}

// a unique_ptr prvalue: the move constructor IS captured, so this one is
// really constructed. (Spelled without make_unique so the C++11 variant of
// this test directory compiles it too.)
void emplace_back_unique_ptr_temporary_ok(std::vector<std::unique_ptr<T>>& v) {
  v.emplace_back(std::unique_ptr<T>(new T(3)));
}

// A user-defined owner, whose constructor IS captured: this one is really
// constructed rather than merely tied.
struct Owner {
  T* p;
  explicit Owner(T* q) : p(q) {}
  ~Owner() { delete p; }
};

void emplace_back_owner_ok(std::vector<Owner>& v) { v.emplace_back(new T(4)); }

// A vector of raw pointers owns nothing, but the vector outlives the call, so
// the pointer stays reachable through it. Same convention as
// vector_insert_ownership.cpp's emplace_back_ok.
void emplace_back_raw_vector_ok(std::vector<T*>& v) { v.emplace_back(new T(5)); }

// Controls on the spellings that already worked, kept so a regression in them
// shows up here too.
void push_back_unique_ptr_ok(std::vector<std::unique_ptr<T>>& v) {
  v.push_back(std::unique_ptr<T>(new T(6)));
}

void emplace_back_moved_named_ok(std::vector<std::unique_ptr<T>>& v) {
  std::unique_ptr<T> u(new T(7));
  v.emplace_back(std::move(u));
}

// TRUE POSITIVES. The vector is local and owns nothing, so what was emplaced
// dies with it.
void local_emplace_back_raw_vector_bad() {
  std::vector<T*> v;
  v.emplace_back(new T(8));
}

void plain_new_leak_bad() { new T(9); }

// A local vector<unique_ptr<T>> owns what it was given: the element is a real
// unique_ptr, which the vector's destructor disposes of.
void local_emplace_back_unique_ptr_ok() {
  std::vector<std::unique_ptr<T>> v;
  v.emplace_back(new T(10));
}

// The same with an element type whose unique_ptr destructor the program never
// names, so the frontend records no procedure for it.
struct U {
  int y;
};

void local_emplace_back_unique_ptr_unnamed_dtor_ok() {
  std::vector<std::unique_ptr<U>> v;
  v.emplace_back(new U());
}

void local_reserve_then_emplace_back_unique_ptr_ok() {
  std::vector<std::unique_ptr<U>> v;
  v.reserve(2);
  v.emplace_back(new U());
  v.emplace_back(new U());
}

void local_emplace_back_unique_ptr_variable_ok() {
  std::vector<std::unique_ptr<U>> v;
  U* p = new U();
  v.emplace_back(p);
}

// known indices reach the element itself
void local_emplace_back_unique_ptr_constant_index_ok() {
  std::vector<std::unique_ptr<U>> v;
  v.emplace_back(new U());
  v[0]->y = 1;
  v.front()->y = 2;
  v.back()->y = 3;
}

// KNOWN LIMITATION, a different root cause: erase() invalidates the erased
// element without running its destructor, so what it owned reads as
// unreachable. An element built by push_back() is reported the same way.
void FP_local_emplace_back_unique_ptr_then_erase_ok() {
  std::vector<std::unique_ptr<U>> v;
  v.emplace_back(new U());
  v.erase(v.begin());
}

// TRUE POSITIVES: ownership taken back out of the element and dropped, and an
// object deleted while the vector still owns it.
void emplace_back_then_release_bad(std::vector<std::unique_ptr<T>>& v) {
  v.emplace_back(new T(11));
  T* p = v.back().release();
  (void)p;
}

void emplace_back_moved_out_then_release_bad(
    std::vector<std::unique_ptr<T>>& v) {
  v.emplace_back(new T(12));
  std::unique_ptr<T> out = std::move(v.back());
  T* p = out.release();
  (void)p;
}

void local_emplace_back_then_delete_bad() {
  std::vector<std::unique_ptr<U>> v;
  U* p = new U();
  v.emplace_back(p);
  delete p;
}

void local_reserve_then_emplace_back_raw_vector_bad() {
  std::vector<U*> v;
  v.reserve(2);
  v.emplace_back(new U());
}

// A custom deleter may hold state that decides whether it deletes anything,
// and a custom allocator may construct the element as it likes: neither is
// taken to own the pointer.
struct StatefulDeleter {
  bool owning = false;
  void operator()(U* p) const {
    if (owning) {
      delete p;
    }
  }
};

void local_emplace_back_stateful_deleter_discards_bad() {
  std::vector<std::unique_ptr<U, StatefulDeleter>> v;
  v.emplace_back(new U());
}

struct NoopDeleter {
  void operator()(U*) const {}
};

void local_emplace_back_noop_deleter_bad() {
  std::vector<std::unique_ptr<U, NoopDeleter>> v;
  v.emplace_back(new U());
}

template <class E>
struct EmptyingAllocator {
  using value_type = E;
  EmptyingAllocator() = default;
  template <class F>
  EmptyingAllocator(const EmptyingAllocator<F>&) {}
  E* allocate(std::size_t n) { return std::allocator<E>().allocate(n); }
  void deallocate(E* p, std::size_t n) { std::allocator<E>().deallocate(p, n); }
  template <class F, class... Args>
  void construct(F* p, Args&&... args) {
    ::new (static_cast<void*>(p)) F(std::forward<Args>(args)...);
  }
  // builds an empty element, whatever pointer it is given
  void construct(std::unique_ptr<U>* p, U*&&) {
    ::new (static_cast<void*>(p)) std::unique_ptr<U>();
  }
};

template <class E, class F>
bool operator==(const EmptyingAllocator<E>&, const EmptyingAllocator<F>&) {
  return true;
}

template <class E, class F>
bool operator!=(const EmptyingAllocator<E>&, const EmptyingAllocator<F>&) {
  return false;
}

using EmptyingVector =
    std::vector<std::unique_ptr<U>, EmptyingAllocator<std::unique_ptr<U>>>;

void local_emplace_back_emptying_allocator_discards_bad() {
  EmptyingVector v;
  v.emplace_back(new U());
}

void emptying_allocator_does_not_own_ok() {
  U* p = new U();
  {
    EmptyingVector v;
    v.emplace_back(std::move(p));
  }
  p->y = 2;
  delete p;
}

// A class-specific operator delete decides what happens to the storage, and
// this one keeps it.
struct KeepsStorage {
  static void operator delete(void*) noexcept {}
};

void local_emplace_back_class_delete_keeps_storage_bad() {
  std::vector<std::unique_ptr<KeepsStorage>> v;
  v.emplace_back(new KeepsStorage());
}

// data(), begin(), rbegin() and an index the model cannot relate to the
// element reach another cell than v[0], so release() through them does not
// reach the element. Once a vector has been reached that way, the elements it
// built from raw pointers are no longer disposed of: the leak is reported.
void local_emplace_back_release_through_data_bad() {
  std::vector<std::unique_ptr<U>> v;
  v.emplace_back(new U());
  v.data()->release();
}

void local_emplace_back_release_through_begin_bad() {
  std::vector<std::unique_ptr<U>> v;
  v.emplace_back(new U());
  v.begin()->release();
}

void local_emplace_back_release_through_rbegin_bad() {
  std::vector<std::unique_ptr<U>> v;
  v.emplace_back(new U());
  v.rbegin()->release();
}

std::size_t index_of_only_element(const std::vector<std::unique_ptr<U>>& v);

void local_emplace_back_release_through_unknown_index_bad() {
  std::vector<std::unique_ptr<U>> v;
  v.emplace_back(new U());
  v[index_of_only_element(v)].release();
}

// The same through a callee, and after the vector is moved or the element
// popped.
void release_through_begin(std::vector<std::unique_ptr<U>>& v) {
  v.begin()->release();
}

void local_emplace_back_release_in_callee_bad() {
  std::vector<std::unique_ptr<U>> v;
  v.emplace_back(new U());
  release_through_begin(v);
}

void local_emplace_back_release_then_move_vector_bad() {
  std::vector<std::unique_ptr<U>> v;
  v.emplace_back(new U());
  v.begin()->release();
  std::vector<std::unique_ptr<U>> w(std::move(v));
}

void local_emplace_back_release_then_pop_back_bad() {
  std::vector<std::unique_ptr<U>> v;
  v.emplace_back(new U());
  v.data()->release();
  v.pop_back();
}

// KNOWN LIMITATION, the price of the above: an element only read through an
// iterator is not disposed of either.
void FP_local_emplace_back_unique_ptr_read_through_begin_ok() {
  std::vector<std::unique_ptr<U>> v;
  v.emplace_back(new U());
  (*v.begin())->y = 1;
}

} // namespace vector_emplace_element_ctor
