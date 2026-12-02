/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "tu_local_extern.h"

namespace extern_template_frontend {

template <class T>
int LocalTagged<T>::get() {
  return T::value;
}

// LocalTagged<LocalTag> is local to this file through its template argument:
// its get, which other files can also name, is not translated here
template struct LocalTagged<LocalTag>;

} // namespace extern_template_frontend
