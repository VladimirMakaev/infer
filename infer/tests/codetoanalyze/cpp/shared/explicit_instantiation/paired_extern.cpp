/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "paired_extern.h"

namespace extern_template_frontend {

template <class T>
T PairedBox<T>::get() const {
  return 2;
}

// the extern declaration is in the paired header, which is translated with
// this file, so PairedBox<int>::get was already captured once here
template struct PairedBox<int>;

} // namespace extern_template_frontend
