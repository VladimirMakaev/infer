/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "box.h"

namespace extern_template_frontend {

template <class T>
T Box<T>::get() const {
  return 2;
}

template struct Box<int>;

} // namespace extern_template_frontend
