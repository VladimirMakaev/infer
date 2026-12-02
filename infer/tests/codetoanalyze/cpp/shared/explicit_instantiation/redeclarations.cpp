/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Incomplete specializations that are not explicit instantiation definitions:
// the method bodies in redeclarations_defs.h must not be translated here.
namespace extern_template_frontend {

template <class T>
struct Fwd;

// forward declaration of an explicit specialization
template <>
struct Fwd<int>;

} // namespace extern_template_frontend

#include "redeclarations_defs.h"

namespace extern_template_frontend {

// repeated explicit instantiation declaration
extern template struct Repeated<int>;

} // namespace extern_template_frontend
