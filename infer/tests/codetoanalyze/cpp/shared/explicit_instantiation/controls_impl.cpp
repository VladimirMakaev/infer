/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "box.h"

namespace extern_template_frontend {

template <class T>
T BoxNoExtern<T>::get() const {
  return 2;
}

template struct BoxNoExtern<int>;

template <class T>
T extern_get() {
  return 2;
}

template int extern_get<int>();

} // namespace extern_template_frontend
