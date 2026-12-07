/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "fixture.h"

void Gate::touch() {}

int gated_first_bad();

int gated_second_bad();

// the incremental analysis analyses the procedures of the changed file and their callees
int entry() { return gated_first_bad() + gated_second_bad(); }
