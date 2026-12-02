/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "extern_template_local.h"

// A forward declaration of an explicit specialization, not an explicit
// instantiation definition: this file must not capture the unused body below,
// which has the same procedure name as the one local_box_bad calls.
namespace {
template <>
struct LocalBox<int>;
} // namespace

#define LOCAL_BOX_VALUE 2
#include "extern_template_local_def.h"
