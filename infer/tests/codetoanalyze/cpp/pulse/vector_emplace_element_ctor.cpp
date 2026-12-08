/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <memory>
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
// real constructor runs when it is captured; libc++ never exposes unique_ptr's
// pointer-constructor to the frontend, so a unique_ptr element is built with the
// unique_ptr models instead, and for any other uncaptured constructor the
// argument is at least kept reachable from the vector, which is what an
// unmodelled container already gets.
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

// A local vector<unique_ptr<T>> frees its elements when it dies: its
// destructor runs each element's destructor, which deletes what the element
// owns. This needs the element to be a unique_ptr that owns the new'd object,
// rather than the new'd pointer itself.
void local_emplace_back_unique_ptr_ok() {
  std::vector<std::unique_ptr<T>> v;
  v.emplace_back(new T(10));
}

// unique_ptr::release() hands ownership back out, and dropping the pointer it
// returns is a real leak. The element is built with the unique_ptr models even
// though libc++ does not expose the pointer constructor, so the new'd object is
// the element's owned pointer and release() returns it.
void emplace_back_then_release_bad(std::vector<std::unique_ptr<T>>& v) {
  v.emplace_back(new T(11));
  T* p = v.back().release();
  (void)p;
}

void emplace_back_then_release_delete_ok(std::vector<std::unique_ptr<T>>& v) {
  v.emplace_back(new T(12));
  T* p = v.back().release();
  delete p;
}

void emplace_back_then_get_ok(std::vector<std::unique_ptr<T>>& v) {
  v.emplace_back(new T(13));
  T* p = v.back().get();
  (void)p;
}

// the same leak when the element's constructor is captured (a unique_ptr
// temporary is moved in): reported with or without the change
void emplace_back_unique_ptr_temporary_then_release_bad(
    std::vector<std::unique_ptr<T>>& v) {
  v.emplace_back(std::unique_ptr<T>(new T(14)));
  T* p = v.back().release();
  (void)p;
}

} // namespace vector_emplace_element_ctor
