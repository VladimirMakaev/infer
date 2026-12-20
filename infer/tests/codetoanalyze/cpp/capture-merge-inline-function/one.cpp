/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#define SHARED_CHECKS
#include "shared.h"

// the capture keeps two.cpp's shared_deref, which has no null check
int one_null_to_deref_bad() { return shared_deref(nullptr); }

int one_null_to_checked_deref_ok() { return shared_checked_deref(nullptr); }
