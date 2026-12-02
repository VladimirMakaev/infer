/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "extern_template.h"

namespace explicit_instantiation {

template <class T>
T ExternBox<T>::get() const {
  return 2;
}

template struct ExternBox<int>;

template <class T>
T NoExternBox<T>::get() const {
  return 2;
}

template struct NoExternBox<int>;

template <class T>
T extern_get() {
  return 2;
}

template int extern_get<int>();

} // namespace explicit_instantiation
