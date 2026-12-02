/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "member_template_extern.h"

namespace extern_template_frontend {

template <class T>
T Holder<T>::get() const {
  return 2;
}

template <class T>
template <class U>
T Holder<T>::convert(U) const {
  return 3;
}

namespace {
struct ConvertTag {};
} // namespace

// a member template specialization whose argument is local to this file
template int Holder<int>::convert<ConvertTag>(ConvertTag) const;

// the members of Holder<int> are not recovered here, because of the member
// template specialization above
template struct Holder<int>;

} // namespace extern_template_frontend
