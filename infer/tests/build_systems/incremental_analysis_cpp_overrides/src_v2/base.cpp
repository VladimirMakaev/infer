/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "fixture.h"

void Gate::touch() {}

int stale_bad();

int entry() { return stale_bad() + 1; }
