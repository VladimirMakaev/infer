/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// Everything here is private to each file that includes this header, and the
// bodies depend on a macro of the includer: the copies of tu_local_null.cpp and
// of tu_local_valid.cpp differ, so they must not share procedures.

namespace {

int* tu_local_anon_get() {
#ifdef TU_LOCAL_ANON_GET_RETURNS_NULL
  return nullptr;
#else
  static int storage;
  return &storage;
#endif
}

// the methods of a class of the anonymous namespace
struct TuLocalAnonGetter {
  int* get() {
#ifdef TU_LOCAL_ANON_GET_RETURNS_NULL
    return nullptr;
#else
    static int storage;
    return &storage;
#endif
  }
};

// only a prototype: each includer defines its own, after its calls
int* tu_local_anon_declared_get();

} // namespace

// a lambda in a static function
static int* tu_local_lambda_get() {
  auto get = []() -> int* {
#ifdef TU_LOCAL_ANON_GET_RETURNS_NULL
    return nullptr;
#else
    static int storage;
    return &storage;
#endif
  };
  return get();
}

// an instance of a static function template
template <class T>
static T* tu_local_template_get() {
#ifdef TU_LOCAL_ANON_GET_RETURNS_NULL
  return nullptr;
#else
  static T storage;
  return &storage;
#endif
}
