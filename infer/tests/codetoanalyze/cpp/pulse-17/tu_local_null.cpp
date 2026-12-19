/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#define TU_LOCAL_ANON_GET_RETURNS_NULL
#include "tu_local_anon.h"
#include "tu_local_virtual.h"
#include "tu_local_virtual_null_helper.h"

// the virtual method, called without and with dynamic dispatch, and the template
// instance call this file's helper, which returns null
int tu_local_virtual_null_bad() {
  return *TuLocalVirtual().TuLocalVirtual::get();
}

int tu_local_virtual_dispatch_null_bad() {
  TuLocalVirtual local;
  TuLocalVirtual* object = &local;
  return *object->get();
}

int tu_local_virtual_template_null_bad() {
  return *tu_local_virtual_template_get<TuLocalVirtual>();
}

int tu_local_virtual_flip_valid_ok() {
  return *TuLocalVirtualFlip().TuLocalVirtualFlip::get();
}

int tu_local_virtual_flip_template_valid_ok() {
  return *tu_local_virtual_template_get<TuLocalVirtualFlip>();
}

// internal_linkage makes the function private to this file, like static;
// tu_local_valid.cpp defines its own function of the same name
__attribute__((internal_linkage)) int* tu_local_internal_get() {
  return nullptr;
}

int tu_local_internal_linkage_null_bad() { return *tu_local_internal_get(); }

// this file's copy of the header function returns null
int tu_local_anon_header_copy_null_bad() { return *tu_local_anon_get(); }

int tu_local_anon_method_null_bad() {
  TuLocalAnonGetter getter;
  return *getter.get();
}

int tu_local_lambda_null_bad() { return *tu_local_lambda_get(); }

int tu_local_template_null_bad() { return *tu_local_template_get<int>(); }

int tu_local_anon_prototype_null_bad() {
  return *tu_local_anon_declared_get();
}

namespace {
int* tu_local_anon_declared_get() { return nullptr; }
} // namespace

// a named namespace, not an anonymous one: the function is defined in
// tu_local_valid.cpp and returns null
namespace anonymous_namespace_api {
int* tu_local_api_get();
} // namespace anonymous_namespace_api

int tu_local_named_namespace_null_bad() {
  return *anonymous_namespace_api::tu_local_api_get();
}
