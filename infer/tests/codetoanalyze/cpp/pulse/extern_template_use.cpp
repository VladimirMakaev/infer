/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "extern_template.h"

namespace explicit_instantiation {

int extern_class_bad(const ExternBox<int>& box) {
  int* p = nullptr;
  if (box.get() == 2) {
    return *p;
  }
  return 0;
}

int extern_class_ok(const ExternBox<int>& box) {
  int* p = nullptr;
  if (box.get() != 2) {
    return *p;
  }
  return 0;
}

int no_extern_class_bad(const NoExternBox<int>& box) {
  int* p = nullptr;
  if (box.get() == 2) {
    return *p;
  }
  return 0;
}

int no_extern_class_ok(const NoExternBox<int>& box) {
  int* p = nullptr;
  if (box.get() != 2) {
    return *p;
  }
  return 0;
}

int extern_function_bad() {
  int* p = nullptr;
  if (extern_get<int>() == 2) {
    return *p;
  }
  return 0;
}

int extern_function_ok() {
  int* p = nullptr;
  if (extern_get<int>() != 2) {
    return *p;
  }
  return 0;
}

int implicit_class_bad(const ImplicitBox<int>& box) {
  int* p = nullptr;
  if (box.get() == 2) {
    return *p;
  }
  return 0;
}

int implicit_class_ok(const ImplicitBox<int>& box) {
  int* p = nullptr;
  if (box.get() != 2) {
    return *p;
  }
  return 0;
}

} // namespace explicit_instantiation
