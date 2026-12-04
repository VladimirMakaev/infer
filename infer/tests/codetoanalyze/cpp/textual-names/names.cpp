// Copyright (c) Facebook, Inc. and its affiliates.
//
// This source code is licensed under the MIT license found in the
// LICENSE file in the root directory of this source tree.

struct Holder {
  int value;
};

bool operator==(const Holder&, const Holder&) {
  int* q = nullptr;
  return *q == 0; // an operator
}

template <typename T>
T deref_template_bad(T* unused) {
  T* q = nullptr;
  return *q; // the template instance deref_template_bad<int>
}

int use_template() { return deref_template_bad<int>(nullptr); }

int ssa_named_local_bad() {
  int* n0 = nullptr;
  return *n0; // a local named like an SSA identifier
}
