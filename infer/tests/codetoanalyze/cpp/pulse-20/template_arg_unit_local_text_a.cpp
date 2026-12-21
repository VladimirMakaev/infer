/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "template_arg_unit_local_text.h"

// called in template_arg_unit_local_text_b.cpp
namespace template_arg_unit_local_text {

template <Text Value>
int* null_pointer() {
  return nullptr;
}

// spelled the way Clang prints an anonymous namespace
template int* null_pointer<"(anonymous namespace)">();

template int* null_pointer<"plain text">();

template <typename T>
int* null_pointer_of() {
  return nullptr;
}

template int* null_pointer_of<SharedCallable>();

} // namespace template_arg_unit_local_text
