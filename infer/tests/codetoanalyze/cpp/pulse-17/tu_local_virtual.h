/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// Classes private to each file that includes this header. Each includer
// defines their static helper in its own way (tu_local_virtual_null_helper.h
// or tu_local_virtual_valid_helper.h), so the virtual method and the template
// instance below, which call it, differ between includers too.
namespace {

struct TuLocalVirtual {
  static int* helper();
  virtual int* get() { return helper(); }
};

// its helper returns null in tu_local_valid.cpp
struct TuLocalVirtualFlip {
  static int* helper();
  virtual int* get() { return helper(); }
};

} // namespace

// a template whose instances for the classes above are private to each file
template <class T>
int* tu_local_virtual_template_get() {
  return T::helper();
}
