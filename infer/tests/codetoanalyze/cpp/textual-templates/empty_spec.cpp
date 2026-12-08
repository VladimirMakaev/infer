/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The specialization of a variadic class template with no arguments, Box<>,
// keeps its name through the Textual round trip, so the reports in its
// methods and in their callers are the native ones.

namespace textual_templates {

template <typename... Ts>
struct Box {
  int* p = nullptr;

  int read_null_bad() {
    int* q = nullptr;
    return *q;
  }

  int read_local_ok() {
    int x = 1;
    int* q = &x;
    return *q;
  }

  int* get_null() { return nullptr; }

  int* get_local(int* x) { return x; }
};

int deref_get_null_bad() {
  Box<> b;
  return *b.get_null();
}

int deref_get_local_ok() {
  Box<> b;
  int x = 2;
  return *b.get_local(&x);
}

int call_read_methods() {
  Box<> b;
  return b.read_null_bad() + b.read_local_ok();
}

// an ordinary true positive, outside any template: kept on every install
int plain_null_deref_bad() {
  int* p = nullptr;
  return *p;
}

} // namespace textual_templates
