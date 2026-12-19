/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "tu_local_anon.h"
#include "tu_local_virtual.h"
#include "tu_local_virtual_valid_helper.h"

int tu_local_virtual_valid_ok() {
  return *TuLocalVirtual().TuLocalVirtual::get();
}

int tu_local_virtual_dispatch_valid_ok() {
  TuLocalVirtual local;
  TuLocalVirtual* object = &local;
  return *object->get();
}

int tu_local_virtual_template_valid_ok() {
  return *tu_local_virtual_template_get<TuLocalVirtual>();
}

// this file's helper of TuLocalVirtualFlip returns null
int tu_local_virtual_flip_null_bad() {
  return *TuLocalVirtualFlip().TuLocalVirtualFlip::get();
}

int tu_local_virtual_flip_template_null_bad() {
  return *tu_local_virtual_template_get<TuLocalVirtualFlip>();
}

namespace tu_local_valid {
int storage;
} // namespace tu_local_valid

__attribute__((internal_linkage)) int* tu_local_internal_get() {
  return &tu_local_valid::storage;
}

int tu_local_internal_linkage_valid_ok() { return *tu_local_internal_get(); }

// this file's copy of the header function returns a valid pointer
int tu_local_anon_header_copy_valid_ok() { return *tu_local_anon_get(); }

int tu_local_anon_method_valid_ok() {
  TuLocalAnonGetter getter;
  return *getter.get();
}

int tu_local_lambda_valid_ok() { return *tu_local_lambda_get(); }

int tu_local_template_valid_ok() { return *tu_local_template_get<int>(); }

int tu_local_anon_prototype_valid_ok() {
  return *tu_local_anon_declared_get();
}

namespace {
int* tu_local_anon_declared_get() { return &tu_local_valid::storage; }
} // namespace

namespace anonymous_namespace_api {
int* tu_local_api_get() { return nullptr; }
} // namespace anonymous_namespace_api
