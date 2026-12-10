/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A class template specialization whose first argument is a negative integer,
// Stride<-1>, given const to another specialization, Wrap<const Stride<-1>>,
// keeps its name through the Textual round trip, so the reports in the methods
// of Wrap<const Stride<-1>> and in their callers are the native ones.

namespace textual_templates {

template <int N>
struct Stride {
  int value;
};

template <typename T>
struct Wrap {
  T* inner;

  int read_null_bad() {
    int* q = nullptr;
    return *q;
  }

  int read_local_ok() {
    int x = 1;
    int* q = &x;
    return *q;
  }
};

int call_negative_stride_methods(Wrap<const Stride<-1>>& w) {
  return w.read_null_bad() + w.read_local_ok();
}

// an ordinary true positive in the same file, outside any template
int negative_arg_plain_null_deref_bad() {
  int* p = nullptr;
  return *p;
}

} // namespace textual_templates
