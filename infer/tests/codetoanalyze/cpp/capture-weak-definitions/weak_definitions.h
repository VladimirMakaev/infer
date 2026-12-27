/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// Each function is defined twice, in weak_definitions_longer_name.cpp with the weak attribute (or
// in inline_definitions_longer_name.cpp, inline) and in strong.cpp without it. The linker keeps
// the strong definition.

int weak_zero_strong_one();

int inline_zero_strong_one();

struct WeakOrStrong {
  int method_weak_zero_strong_one();
};

template <typename T>
int specialized_weak_zero_strong_one();
