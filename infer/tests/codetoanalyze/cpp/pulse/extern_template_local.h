/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// Each including file has its own LocalBox, but the specializations share one
// procedure name.
namespace {
template <class T>
struct LocalBox;
} // namespace
