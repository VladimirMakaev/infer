/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "thing.h"

// value-initialisation zero-initialises the fields of [Thing]: the analysis looks [Thing] up, so the
// summary depends on thing.h and a change to it invalidates the summary
void value_init_depends_on_header() { new Thing(); }

// the true-positive control: a field access depends on thing.h with or without this change
void field_access_depends_on_header(Thing* t) { t->x = 1; }

// does not name [Thing]: never invalidated
int unrelated() { return 0; }
