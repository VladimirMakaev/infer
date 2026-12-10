/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// each including unit defines the variables declared here with values of its own:
// internal_linkage_tu1.cpp in the anonymous namespace of its source file, after a first use, and
// internal_linkage_tu2.cpp in this header
namespace internal_linkage {
namespace {
extern const int kDeclaredCount;
extern int* const kDeclaredPointer;
#ifdef INTERNAL_LINKAGE_DEFINE_DECLARED
int declared_storage = 0;
const int kDeclaredCount = 8;
int* const kDeclaredPointer = &declared_storage;
#endif
} // namespace
} // namespace internal_linkage
