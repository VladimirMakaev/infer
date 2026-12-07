/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

#include "untranslated/extern_constants.h"

// This header is translated, and only untranslated_extern_definition.cpp
// includes it: its constant has one definition.
namespace untranslated_extern {
constexpr mode private_value = mode::first;
} // namespace untranslated_extern
