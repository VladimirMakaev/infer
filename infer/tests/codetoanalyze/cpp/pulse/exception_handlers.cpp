/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

namespace exception_handlers {

// the only C++ throw Pulse models as an exception: a copy constructor that is not noexcept
struct MayThrow {
  int value;
  explicit MayThrow(int n) : value(n) {}
  MayThrow(const MayThrow& other) : value(other.value) {
    if (other.value < 0) {
      throw 1;
    }
  }
};

struct AlwaysThrows {
  int value;
  explicit AlwaysThrows(int n) : value(n) {}
  AlwaysThrows(const AlwaysThrows&) { throw 1; }
};

struct Holder {
  AlwaysThrows member;
  explicit Holder(int n) : member(n) {}
  Holder(const Holder& other) : member(other.member) {}
};

void take(AlwaysThrows) {}

void copy_always_throws(const AlwaysThrows& a) { AlwaysThrows copy(a); }

void copy_may_throw(const MayThrow& m) { MayThrow copy(m); }

int copy_succeeds_then_deref_bad() {
  MayThrow m(1);
  MayThrow copy(m);
  int* p = nullptr;
  return *p + copy.value;
}

int copy_always_throws_then_deref_ok(const AlwaysThrows& a) {
  AlwaysThrows copy(a);
  int* p = nullptr;
  return *p + copy.value;
}

// Limitation: an exception raised by a callee does not reach the enclosing handler, the
// raising path is dropped instead
int FN_copy_throws_caught_bad() {
  MayThrow m(-1);
  try {
    MayThrow copy(m);
  } catch (...) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int FN_argument_copy_throws_caught_bad(const AlwaysThrows& a) {
  try {
    take(a);
  } catch (...) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int FN_copy_throws_catch_all_then_deref_bad(const AlwaysThrows& a) {
  try {
    AlwaysThrows copy(a);
  } catch (...) {
  }
  int* p = nullptr;
  return *p;
}

int FN_helper_throws_caught_bad(const AlwaysThrows& a) {
  try {
    copy_always_throws(a);
  } catch (...) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int FN_helper_may_throw_caught_bad() {
  MayThrow m(-1);
  try {
    copy_may_throw(m);
  } catch (...) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

int FN_member_copy_throws_caught_bad(const Holder& h) {
  try {
    Holder copy(h);
  } catch (...) {
    int* p = nullptr;
    return *p;
  }
  return 0;
}

} // namespace exception_handlers
