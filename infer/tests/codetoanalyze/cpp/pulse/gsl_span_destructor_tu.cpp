/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
#include "gsl_span_destructor_tu.h"

namespace gsl_span_destructor_tu {

int unknown_destructor_may_write_pointee_bad() {
  int a = 0;
  {
    gsl::span<Sets> s(&a);
  }
  if (a != 0) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

void unknown_destructor_may_free_ok() {
  int* p = new int(1);
  {
    gsl::span<Owns> s(p);
  }
}

int destructor_in_other_translation_unit_writes_pointee_bad() {
  int a = 0;
  {
    gsl::span<Elsewhere> s(&a);
  }
  if (a != 0) {
    int* q = nullptr;
    return *q;
  }
  return 0;
}

} // namespace gsl_span_destructor_tu
