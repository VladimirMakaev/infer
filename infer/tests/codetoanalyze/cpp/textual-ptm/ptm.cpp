/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The frontend does not model the value of a pointer to a member function, static or not: the
// procedures below take one, and the Textual round trip keeps their bodies, so it reports what the
// native capture reports.

#include <stdlib.h>

struct OnceFlag {
  bool done;
};

template <class F, class T>
void call_once(OnceFlag& flag, F&& f, T&& arg) {
  if (!flag.done) {
    flag.done = true;
    f(arg);
  }
}

template <class F, class T>
void call_once_member(OnceFlag& flag, F&& f, T&& obj) {
  if (!flag.done) {
    flag.done = true;
    (obj->*f)();
  }
}

template <class T>
void invoke_member(void (T::*f)(), T* obj) {
  (obj->*f)();
}

class Lazy {
 public:
  explicit Lazy(int* value) : value_(value) {}

  // a lazily initialised accessor: the static init function is materialised in a temporary
  int* value() {
    call_once(once_, &Lazy::init_once, this);
    return value_;
  }

  // the same with a pointer to a member function
  int* value_member() {
    call_once_member(once_, &Lazy::init, this);
    return value_;
  }

  // a pointer to a member function passed by value
  int* value_by_value() {
    invoke_member(&Lazy::init, this);
    return value_;
  }

  void init_or_die() {
    call_once(once_, &Lazy::init_once, this);
    exit(1);
  }

 private:
  static void init_once(Lazy* lazy) { lazy->once_.done = true; }

  void init() { once_.done = true; }

  OnceFlag once_{false};
  int* value_;
};

int lazy_null_bad() {
  Lazy lazy(nullptr);
  return *lazy.value();
}

int lazy_ok() {
  int x = 0;
  Lazy lazy(&x);
  return *lazy.value();
}

int lazy_member_null_bad() {
  Lazy lazy(nullptr);
  return *lazy.value_member();
}

int lazy_by_value_null_bad() {
  Lazy lazy(nullptr);
  return *lazy.value_by_value();
}

void deref_after_init_or_die_ok() {
  int x = 0;
  Lazy lazy(&x);
  lazy.init_or_die();
  int* p = nullptr;
  *p = 1;
}
