/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "weak_definitions.h"

// an inline definition, in a file whose name is longer than strong.cpp's: at most a discardable
// symbol is emitted for it, and the linker uses the strong definition

inline int inline_zero_strong_one() { return 0; }
