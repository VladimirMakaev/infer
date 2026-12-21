/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "template_arg_unit_local_text.h"

// the definitions are in template_arg_unit_local_text_a.cpp
namespace template_arg_unit_local_text {

int namespace_like_text_deref_bad() {
  return *null_pointer<"(anonymous namespace)">();
}

int plain_text_deref_bad() { return *null_pointer<"plain text">(); }

int shared_lambda_deref_bad() { return *null_pointer_of<SharedCallable>(); }

} // namespace template_arg_unit_local_text
