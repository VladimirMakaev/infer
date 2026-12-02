/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#define TAG_VALUE 1
#include "extern_template_tagged.h"

namespace explicit_instantiation {

template <class T>
int Tagged<T>::get() {
  return T::value;
}

int tagged_bad() {
  int* p = nullptr;
  if (Tagged<Tag>::get() == 1) {
    return *p;
  }
  return 0;
}

int tagged_ok() {
  int* p = nullptr;
  if (Tagged<Tag>::get() != 1) {
    return *p;
  }
  return 0;
}

} // namespace explicit_instantiation
