/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Every kind of declaration the clang plugin names after the file it is in. No standard header, so
// the names depend only on where this file is and how the build reaches it.
#pragma once

struct Holder {
  union { // anonymous union member
    int i;
    float f;
  };
  int read() const { return i; }
};

struct WithAnonMember {
  struct { // unnamed struct with a method
    int deref() const {
      int* p = nullptr;
      return *p;
    }
  } member;
};

enum { kAnonEnumValue = 1 };

namespace {
inline int* null_in_anon_ns() { return nullptr; }
} // namespace

inline int deref_in_anon_ns() { return *null_in_anon_ns(); }

// template arguments that are a lambda or an unnamed struct are spelled with their location
template <class F>
int call_it(F f) {
  return f();
}

inline int via_template() {
  return call_it([]() { return 1; });
}

template <class T>
struct Box {
  T t;
  int get() const { return 0; }
};

inline int box_of_anon() {
  Box<decltype(WithAnonMember::member)> b{};
  return b.get();
}

inline int lambda_npe() {
  auto f = []() {
    int* p = nullptr;
    return *p;
  };
  return f();
}
