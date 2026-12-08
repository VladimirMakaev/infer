/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstdio>
#include <memory>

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

} // namespace trivial_destructor_delete
