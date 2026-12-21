/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdio>
#include <memory>
#include <optional>

namespace trivial_destructor_delete {

struct Pod {
  int* p;
};

// a trivially destructible struct: deleting it does not free what it points to
void delete_pod_leaks_member_bad() {
  Pod* s = new Pod{new int(1)};
  delete s;
}

void delete_pod_after_member_ok() {
  Pod* s = new Pod{new int(1)};
  delete s->p;
  delete s;
}

void unique_ptr_pod_leaks_member_bad() { std::unique_ptr<Pod> s(new Pod{new int(1)}); }

void shared_ptr_pod_leaks_member_bad() { std::shared_ptr<Pod> s(new Pod{new int(1)}); }

int use_after_delete_pod_bad() {
  Pod* s = new Pod{nullptr};
  delete s;
  return s->p == nullptr;
}

struct Owner {
  explicit Owner(int* q) : p(q) {}
  ~Owner() { delete p; }
  int* p;
};

// the destructor frees the member
void delete_owner_ok() {
  Owner* s = new Owner(new int(1));
  delete s;
}

// the default deleter deletes the FILE, so it is never closed
void unique_ptr_file_default_deleter_bad(const char* path) {
  std::unique_ptr<FILE> f(fopen(path, "r"));
}

void unique_ptr_file_fclose_deleter_ok(const char* path) {
  std::unique_ptr<FILE, int (*)(FILE*)> f(fopen(path, "r"), fclose);
}

struct CopyCounted {
  explicit CopyCounted(int* q) : p(q) {}
  CopyCounted(const CopyCounted& other) : p(other.p) {}
  int* p;
};

// FALSE NEGATIVE: the destructor is trivial, but the user copy constructor makes the class not
// trivially copyable, which is the only test available, so the destructor is still called as an
// unknown function and the member is not reported
void FN_delete_copy_counted_leaks_member_bad() {
  CopyCounted* s = new CopyCounted(new int(1));
  delete s;
}

#if __cplusplus >= 201703L
// std::optional<int> is trivially copyable, so its destructor is trivial, but it is modelled: the
// model destroys the contained value, which a pointer into it can no longer read
int delete_optional_then_use_contained_bad() {
  auto* o = new std::optional<int>(7);
  int* p = &**o;
  delete o;
  return *p;
}

int unique_ptr_optional_then_use_contained_bad() {
  int* p;
  {
    std::unique_ptr<std::optional<int>> o(new std::optional<int>(7));
    p = &**o;
  }
  return *p;
}

int shared_ptr_optional_then_use_contained_bad() {
  int* p;
  {
    std::shared_ptr<std::optional<int>> o(new std::optional<int>(7));
    p = &**o;
  }
  return *p;
}

int delete_optional_after_use_contained_ok() {
  auto* o = new std::optional<int>(7);
  int* p = &**o;
  int x = *p;
  delete o;
  return x;
}

// this suite's .inferconfig has a free pattern that matches the destructor of
// std::optional<TrivialFreeTag> alone: deleting the optional runs the built-in model, not the free
struct TrivialFreeTag {
  int v;
};

void delete_optional_named_like_free_pattern_ok() {
  auto* o = new std::optional<TrivialFreeTag>(TrivialFreeTag{1});
  delete o;
}

int delete_optional_named_like_free_pattern_then_use_bad() {
  auto* o = new std::optional<TrivialFreeTag>(TrivialFreeTag{1});
  int* p = &(**o).v;
  delete o;
  return *p;
}

// the analysis goes on after the delete
void leak_after_delete_optional_named_like_free_pattern_bad() {
  auto* o = new std::optional<TrivialFreeTag>(TrivialFreeTag{1});
  delete o;
  int* q = new int(1);
  *q = 2;
}
#endif

namespace unmodelled {
template <typename T>
struct optional {
  T* p;
};
} // namespace unmodelled

// trivially copyable and not modelled, although named like the standard class: its destructor is
// still not called, so the member's leak is reported
void delete_unmodelled_optional_leaks_member_bad() {
  auto* o = new unmodelled::optional<int>{new int(1)};
  delete o;
}

} // namespace trivial_destructor_delete

// this suite's --pulse-model-return-nullable pattern matches the name of this struct's destructor
struct dangerous_trivial_pod {
  int* p;
};

namespace trivial_destructor_delete {

// the pattern is for functions of the program: the trivial destructor is still not called, so
// the member's leak is reported
void delete_pod_named_like_pattern_leaks_member_bad() {
  auto* s = new dangerous_trivial_pod{new int(1)};
  delete s;
}

} // namespace trivial_destructor_delete
