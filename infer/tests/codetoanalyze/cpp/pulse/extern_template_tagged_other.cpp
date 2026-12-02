/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// A valid explicit instantiation definition after an extern declaration, of
// this file's own Tagged<Tag>, whose get returns 2. It must not be captured
// here: it has the same procedure name as the Tagged<Tag>::get that tagged_bad
// calls.
#define TAG_VALUE 2
#include "extern_template_tagged_extern.h"

namespace explicit_instantiation {

template <class T>
int Tagged<T>::get() {
  return T::value;
}

template struct Tagged<Tag>;

} // namespace explicit_instantiation
