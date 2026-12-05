/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <cstring>

namespace memset_base_subobject {

struct Base {
  int* p;
};

struct Derived : Base {
  int n;
};

// writing the base subobject leaves its pointer null
int memset_base_subobject_bad() {
  Derived d;
  int x = 0;
  d.p = &x;
  d.n = 1;
  std::memset(&d, 0, sizeof(Base));
  return *d.p;
}

int memset_base_subobject_keeps_derived_field_ok() {
  Derived d;
  int x = 0;
  d.p = &x;
  d.n = 1;
  std::memset(&d, 0, sizeof(Base));
  return d.n;
}

} // namespace memset_base_subobject
