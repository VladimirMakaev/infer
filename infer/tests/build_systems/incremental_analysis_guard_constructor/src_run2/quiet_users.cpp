/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "quiet.h"

void forward_quiet_bad() { ForwardQuiet quiet; }

void reverse_quiet_ok() { ReverseQuiet quiet; }
