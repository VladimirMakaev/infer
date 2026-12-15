/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once
// main.cpp includes this header only through a symbolic link to its directory
namespace internal_exclude_via_link {
int fun(int a) { return a; }
} // namespace internal_exclude_via_link
