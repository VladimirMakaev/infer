/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Included once per file, after extern_template_local.h and a definition of
// LOCAL_BOX_VALUE.
namespace {
template <>
struct LocalBox<int> {
  int get() const { return LOCAL_BOX_VALUE; }
};
} // namespace
