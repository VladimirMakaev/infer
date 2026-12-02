/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "nested_record.h"
#include "nested_record_extern.h"

namespace extern_template_frontend {

template <class T>
T Shape<T>::Nested::get() const {
  return 2;
}

// the nested record of the instantiation is in the paired header, and its
// method body is in this file
template struct Shape<int>;

} // namespace extern_template_frontend
