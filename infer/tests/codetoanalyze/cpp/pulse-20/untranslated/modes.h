/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

// This header is not translated, see --skip-translation-headers in the
// Makefile.
namespace untranslated_modes {

enum class mode : int { first = 7, second = 9 };

// internal linkage: each file that includes this header has its own constant,
// whose value is chosen by the file
constexpr mode value = mode::LOCAL_MODE;

} // namespace untranslated_modes
