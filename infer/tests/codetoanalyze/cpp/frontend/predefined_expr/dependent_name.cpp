/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The initializer of a static member of a class template is translated for the
// template itself, where the enclosing function is dependent and clang computes
// no name: the name is an array of the function with no initializer.

void log_name(const char* name);

template <class T>
struct Named {
  static const char* name;
  static int logged;
};

template <class T>
const char* Named<T>::name = [] { return __func__; }();

template <class T>
int Named<T>::logged = [] {
  log_name(__PRETTY_FUNCTION__);
  return 1;
}();

// outside a template the name is the literal clang computed
struct Plain {
  static const char* name;
};

const char* Plain::name = [] { return __func__; }();
